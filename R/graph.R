# The match path describes a current realpath or a prospective pathname. It is
# not an inode identity, and never identifies the creator of an existing file.
probe_graph_path <- function(path) {
  if (!file.exists(path)) {
    return(list(exists = FALSE, link = suppressWarnings(Sys.readlink(path))))
  }
  info <- suppressWarnings(file.info(path, extra_cols = FALSE))
  physical <- if (!is.na(info$isdir)) {
    tryCatch(
      normalizePath(path, winslash = "/", mustWork = TRUE),
      error = function(e) NULL
    )
  }
  list(exists = TRUE, info = info, physical = physical)
}

inspect_graph_path <- function(path, root, probe = probe_graph_path) {
  unknown <- function(reason) {
    list(
      match_path = path,
      identity = "unresolved",
      reason = reason,
      scope = "unknown",
      state = list(
        exists = NULL,
        type = "unknown",
        size = NULL,
        modified = NULL
      )
    )
  }
  tryCatch(
    withCallingHandlers(
      {
        cursor <- path
        suffix <- character()
        repeat {
          entry <- probe(cursor)
          if (entry$exists) {
            info <- entry$info
            if (is.na(info$isdir)) {
              return(unknown("file_metadata_unavailable"))
            }
            physical <- entry$physical
            if (is.null(physical)) {
              return(unknown("realpath_unavailable"))
            }
            if (!length(suffix)) {
              state <- list(
                exists = TRUE,
                type = if (info$isdir) "directory" else "file",
                size = unname(info$size),
                modified = as.numeric(info$mtime)
              )
              identity <- "existing_realpath"
            } else {
              if (!isTRUE(info$isdir)) {
                return(unknown("non_directory_ancestor"))
              }
              if (file.access(cursor, 1L) != 0L) {
                return(unknown("directory_access_unavailable"))
              }
              if (".." %in% suffix) {
                return(unknown("missing_parent_component"))
              }
              suffix <- suffix[!suffix %in% c("", ".")]
              physical <- do.call(file.path, as.list(c(physical, suffix)))
              state <- list(
                exists = FALSE,
                type = "missing",
                size = NULL,
                modified = NULL
              )
              identity <- "prospective_path"
            }
            return(list(
              match_path = physical,
              identity = identity,
              reason = NULL,
              scope = if (is_within(physical, root)) {
                "inside_root"
              } else {
                "outside_root"
              },
              state = state
            ))
          }
          link <- entry$link
          if (!is.na(link) && nzchar(link)) {
            return(unknown("symlink_target_unresolved"))
          }
          parent <- dirname(cursor)
          if (identical(parent, cursor)) {
            return(unknown("existing_ancestor_unavailable"))
          }
          suffix <- c(basename(cursor), suffix)
          cursor <- parent
        }
      },
      warning = function(w) stop(conditionMessage(w), call. = FALSE)
    ),
    error = function(e) unknown("path_inspection_failed")
  )
}

# Discard vertices with no incoming edges in topological order. On a DAG
# this proves that no component can contain a cycle without loading igraph
# into a short-lived CLI process. Parallel edges count separately.
cycle_membership <- function(edges) {
  nodes <- unique(c(edges))
  n <- length(nodes)
  from <- match(edges[, 1L], nodes)
  to <- match(edges[, 2L], nodes)
  adjacent <- split(to, factor(from, levels = seq_len(n)))
  degree <- tabulate(to, nbins = n)
  queue <- integer(n)
  ready <- which(!degree)
  tail <- length(ready)
  queue[seq_len(tail)] <- ready
  for (i in seq_len(n)) {
    if (i > tail) {
      graph <- igraph::graph_from_edgelist(edges, directed = TRUE)
      return(igraph::components(graph, mode = "strong")$membership)
    }
    for (target in adjacent[[queue[[i]]]]) {
      degree[[target]] <- degree[[target]] - 1L
      if (!degree[[target]]) {
        tail <- tail + 1L
        queue[[tail]] <- target
      }
    }
  }
  NULL
}

build_dependency_graph <- function(io, scripts, root, policy = list(), diagnostics = list(),
                                   warnings_only = FALSE) {
  files <- accesses <- dependencies <- findings <- long_evaluations <- list()
  evaluations <- new.env(parent = emptyenv())
  io_keys <- vapply(io, `[[`, "", "key")
  names(io_keys) <- vapply(io, `[[`, "", "id")
  io_index <- list2env(as.list(io_keys), parent = emptyenv())
  access_records <- function(ids) accesses[as.integer(substring(ids, 8L))]
  evaluate <- function(code, access_ids, file_ids, determination, subject_scripts = character()) {
    if (warnings_only && determination$determination == "not_holds") return(invisible(NULL))
    related_io <- unique(vapply(access_records(access_ids), `[[`, "", "io_id"))
    file_records <- files[as.integer(substring(file_ids, 6L))]
    entities <- c(unlist(mget(related_io, io_index, inherits = FALSE), use.names = FALSE),
                  vapply(file_records, `[[`, "", "key"),
                  vapply(subject_scripts, script_key, ""))
    evaluation <- c(
      list(code = code, key = finding_key(code, entities)),
      determination
    )
    if (nchar(evaluation$key, type = "bytes") > 10000L) {
      long_evaluations[[evaluation$key]] <<- evaluation
    } else {
      assign(evaluation$key, evaluation, evaluations)
    }
    evaluation[-1L]
  }
  cache <- new.env(parent = emptyenv())
  path_entries <- new.env(parent = emptyenv())
  probe <- function(path) {
    if (nchar(path, type = "bytes") > 10000L) {
      return(probe_graph_path(path))
    }
    entry <- get0(path, path_entries, inherits = FALSE)
    if (is.null(entry)) {
      entry <- probe_graph_path(path)
      assign(path, entry, path_entries)
    }
    entry
  }
  node_index <- new.env(parent = emptyenv())
  long_node_keys <- list()
  unresolved <- character()
  inspect <- function(path) {
    if (nchar(path, type = "bytes") > 10000L) {
      return(inspect_graph_path(path, root, probe))
    }
    info <- get0(path, cache, inherits = FALSE)
    if (is.null(info)) {
      info <- inspect_graph_path(path, root, probe)
      assign(path, info, cache)
    }
    info
  }
  add_finding <- function(
    code,
    severity,
    message,
    access_ids = character(),
    file_ids = character(),
    dependency_ids = character(),
    cycle_ids = character(),
    determination = audit_determination("holds"),
    subject_scripts = character()
  ) {
    if (warnings_only && severity != "warning") return(invisible(NULL))
    evidence <- access_records(access_ids)
    verdict <- evaluate(code, access_ids, file_ids, determination, subject_scripts)
    findings[[length(findings) + 1L]] <<- c(list(
      id = paste0("finding:", length(findings) + 1L),
      code = code,
      severity = severity,
      message = message,
      scripts = as.list(sort(
        unique(c(subject_scripts, vapply(evidence, `[[`, "", "script"))),
        method = "radix"
      )),
      io_ids = as.list(unique(vapply(evidence, `[[`, "", "io_id"))),
      access_ids = as.list(unique(access_ids)),
      file_ids = as.list(unique(file_ids)),
      dependency_ids = as.list(unique(dependency_ids)),
      cycle_ids = as.list(cycle_ids)
    ), verdict)
  }
  report_policy <- function(code, message, access_ids, file_ids, verdict,
                            subject_scripts = character(), severity = "warning") {
    if (verdict$determination == "not_holds") {
      evaluate(code, access_ids, file_ids, verdict, subject_scripts)
    } else {
      add_finding(
        code, if (verdict$determination == "undetermined") "info" else severity,
        message, access_ids, file_ids, determination = verdict, subject_scripts = subject_scripts
      )
    }
  }
  for (record in io) {
    if (length(record$path$unresolved) || !length(record$path$candidates) ||
        length(record$destination$unresolved)) {
      unresolved <- c(unresolved, record$id)
    }
    for (i in seq_along(record$path$candidates)) {
      candidate <- record$path$candidates[[i]]
      file_id <- NULL
      reason <- candidate$reason
      if (record$resource == "search") {
        reason <- reason %or% "filesystem_search"
      } else if (record$operation == "delete") {
        reason <- reason %or% "deletion_candidate"
      } else if (record$operation %in% c("copy", "move")) {
        reason <- reason %or% "transfer_candidate"
      } else if (!is.null(candidate$anchored_path)) {
        info <- inspect(candidate$anchored_path)
        key <- file_key(info$match_path, info$identity == "unresolved")
        long_key <- nchar(key, type = "bytes") > 10000L
        file_id <- if (long_key) long_node_keys[[key]] else {
          get0(key, node_index, inherits = FALSE)
        }
        if (is.null(file_id)) {
          file_id <- paste0("file:", length(files) + 1L)
          if (long_key) {
            long_node_keys[[key]] <- file_id
          } else {
            assign(key, file_id, node_index)
          }
          files[[file_id]] <- c(
            list(id = file_id, key = key, paths = list(candidate$anchored_path)),
            info
          )
        } else {
          files[[file_id]]$paths <- as.list(unique(c(
            unlist(files[[file_id]]$paths),
            candidate$anchored_path
          )))
        }
        if (!is.null(info$reason)) reason <- info$reason
      }
      if (is.null(file_id) && is.null(reason)) {
        reason <- "path_unresolved"
      }
      if (!is.null(reason) && !reason %in% c("filesystem_search", "deletion_candidate", "transfer_candidate")) {
        unresolved <- c(unresolved, record$id)
      }
      if (candidate$reachability != "potential") {
        reason <- switch(
          candidate$reachability,
          inactive = "inactive_code",
          deferred = "function_not_called",
          quoted = "quoted_code"
        )
      }
      id <- paste0("access:", length(accesses) + 1L)
      accesses[[id]] <- list(
        id = id,
        io_id = record$id,
        candidate_index = i,
        script = record$script,
        operation = record$operation,
        file_id = file_id,
        contributes = is.null(reason),
        reason = reason
      )
      if (
        candidate$reachability == "potential" &&
          !is.null(file_id) &&
          files[[file_id]]$identity == "unresolved"
      ) {
        add_finding(
          "file_identity_unresolved",
          "warning",
          "File path matching could not be established; see the file identity reason.",
          id,
          file_id,
          determination = audit_determination(
            "undetermined",
            "identity_unresolved",
            info$reason,
            paste0("/graph/files/", as.integer(substring(file_id, 6L)) - 1L, "/match_path")
          )
        )
      }
    }
  }
  selected <- Filter(function(x) x$contributes, accesses)
  writes <- Filter(function(x) x$operation == "write", selected)
  reads <- Filter(function(x) x$operation == "read", selected)
  writers <- if (length(writes)) {
    split(names(writes), vapply(writes, `[[`, "", "file_id"))
  } else {
    list()
  }
  source_paths <- vapply(
    scripts,
    function(x) {
      if (x$status == "not_followed") {
        return(NA_character_)
      }
      inspect(file.path(root, x$path))$match_path
    },
    ""
  )
  script_paths <- vapply(scripts, `[[`, "", "path")
  records <- io
  names(records) <- vapply(io, `[[`, "", "id")
  arcs <- list()
  for (read in reads) {
    file <- files[[read$file_id]]
    producers <- writers[[read$file_id]] %or% character()
    source_script <- NULL
    if (records[[read$io_id]]$resource == "code") {
      matched <- which(!is.na(source_paths) & source_paths == file$match_path)
      if (length(matched) == 1L) source_script <- script_paths[[matched]]
    }
    status <- if (length(producers)) {
      "producer_candidates"
    } else if (isTRUE(file$state$exists) && file$state$type == "file") {
      "existing_external_input"
    } else if (identical(file$state$exists, FALSE)) {
      "missing_input"
    } else {
      "input_state_unknown"
    }
    id <- paste0("dependency:", length(dependencies) + 1L)
    dependencies[[id]] <- list(
      id = id,
      file_id = read$file_id,
      reader = read$id,
      producers = as.list(producers),
      source_script = source_script,
      input_status = status
    )
    for (producer in producers) {
      # A read/update within one script is recorded separately from a cycle
      # between scripts. Static source order does not identify a file version.
      from <- accesses[[producer]]$script
      if (from != read$script) {
        arcs[[length(arcs) + 1L]] <- list(
          from = from,
          to = read$script,
          dependency_id = id,
          access_ids = c(producer, read$id)
        )
      }
    }
    if (!is.null(source_script)) {
      arcs[[length(arcs) + 1L]] <- list(
        from = source_script,
        to = read$script,
        dependency_id = id,
        access_ids = read$id
      )
    }
    if (status == "existing_external_input") {
      add_finding(
        "existing_external_input",
        "info",
        "Input exists; no contributing writer was found in the analyzed candidates.",
        read$id,
        read$file_id,
        id
      )
    }
    if (status == "missing_input") {
      add_finding(
        "missing_input",
        "warning",
        "Input is missing and no contributing writer was found in the analyzed candidates.",
        read$id,
        read$file_id,
        id
      )
    }
    if (status == "input_state_unknown") {
      add_finding(
        "input_state_unknown",
        "warning",
        "Input is not confirmed to be an existing file or a prospective output.",
        read$id,
        read$file_id,
        id,
        determination = audit_determination(
          "undetermined",
          "unresolved_path",
          "input_state_unknown",
          paste0("/graph/files/", as.integer(substring(read$file_id, 6L)) - 1L, "/state")
        )
      )
    }
    if (status %in% c("existing_external_input", "missing_input")) {
      opposite <- if (status == "missing_input") "existing_external_input" else "missing_input"
      evaluate(opposite, read$id, read$file_id, audit_determination("not_holds"))
    }
    local <- producers[vapply(
      producers,
      function(x) accesses[[x]]$script == read$script,
      logical(1)
    )]
    if (length(local)) {
      add_finding(
        "same_script_read_write",
        "info",
        "The script both reads and writes this path; file versions and execution order are not observed.",
        c(read$id, local),
        read$file_id,
        id
      )
    }
  }
  for (file_id in names(writers)) {
    ids <- writers[[file_id]]
    if (length(unique(vapply(accesses[ids], `[[`, "", "io_id"))) > 1L) {
      add_finding(
        "multiple_writer_candidates",
        "warning",
        "Several source locations may write this path; an actual overwrite has not been observed.",
        ids,
        file_id
      )
    } else {
      evaluate(
        "multiple_writer_candidates", ids, file_id,
        audit_determination("not_holds")
      )
    }
  }
  cycles <- list()
  membership <- if (length(arcs)) {
    edges <- do.call(rbind, lapply(arcs, function(x) c(x$from, x$to)))
    cycle_membership(edges)
  }
  if (length(membership)) {
    groups <- lapply(
      split(names(membership), membership),
      sort,
      method = "radix"
    )
    groups <- groups[order(vapply(groups, `[[`, "", 1L), method = "radix")]
    # Each edge can belong to at most one strongly connected component.
    from <- membership[edges[, 1L]]
    inside <- from == membership[edges[, 2L]]
    by_component <- split(arcs[inside], from[inside])
    for (group in groups) {
      internal <- by_component[[as.character(membership[[group[[1L]]]])]]
      if (!length(internal)) next
      dependency_ids <- unique(vapply(internal, `[[`, "", "dependency_id"))
      access_ids <- unique(unlist(
        lapply(internal, `[[`, "access_ids"),
        use.names = FALSE
      ))
      file_ids <- unique(vapply(
        dependencies[dependency_ids],
        `[[`,
        "",
        "file_id"
      ))
      id <- paste0("cycle:", length(cycles) + 1L)
      cycles[[id]] <- list(
        id = id,
        scripts = as.list(group),
        dependency_ids = as.list(dependency_ids)
      )
      add_finding(
        "dependency_cycle_candidate",
        "warning",
        "Static dependencies form a cycle; branch compatibility and runtime execution are not established.",
        access_ids,
        file_ids,
        dependency_ids,
        id
      )
    }
  }
  uncertain_scripts <- character()
  if (length(policy$entrypoints)) {
    uncertain_scripts <- unique(c(
      vapply(records[unique(unresolved)], `[[`, "", "script"),
      vapply(Filter(function(x) x$status != "parsed", scripts), `[[`, "", "path"),
      vapply(Filter(function(x) !is.null(x$script), diagnostics), `[[`, "", "script")
    ))
  }
  evaluate_project_policy(
    policy, root, files, reads, writes, dependencies, script_paths, report_policy,
    uncertain_scripts, warnings_only
  )
  ordered_evaluations <- c(as.list(evaluations, all.names = TRUE), long_evaluations)
  list(
    graph = list(
      files = unname(files),
      accesses = unname(accesses),
      dependencies = unname(dependencies),
      cycles = unname(cycles),
      unresolved_io_ids = as.list(unique(unresolved))
    ),
    findings = findings,
    evaluations = unname(ordered_evaluations[sort(
      enc2utf8(names(ordered_evaluations) %or% character()), method = "radix"
    )])
  )
}
