context_index <- function(records, field) {
  stats::setNames(records %or% list(), vapply(records, `[[`, "", field))
}

context_targets <- function(audit) {
  root <- sub("/$", "", audit$root)
  absolute <- function(path) {
    if (grepl("^/|^[A-Za-z]:[/\\\\]", path)) path else paste0(root, "/", path)
  }
  descriptor <- function(type, key, label, record, aliases) {
    list(type = type, key = key, label = label, record = record, aliases = sort_keys(aliases))
  }
  scripts <- lapply(audit$scripts, function(script) {
    descriptor("script", script$key, script$path, script, c(script$path, absolute(script$path)))
  })
  definitions <- lapply(audit$definitions, function(definition) {
    descriptor("function", definition$key, definition$name, definition, definition$name)
  })
  paths <- lapply(audit$graph$files, function(file) {
    aliases <- c(file$match_path, unlist(file$paths, use.names = FALSE))
    relative <- vapply(aliases, function(path) policy_project_path(path, audit$root) %or% "", "")
    descriptor("path", file$key, file$match_path, file, c(aliases, relative[nzchar(relative)]))
  })
  recorded <- sort_keys(unlist(lapply(paths, `[[`, "aliases"), use.names = FALSE))
  for (file in audit$files) {
    path <- absolute(file$path)
    if (path %in% recorded) next
    paths[[length(paths) + 1L]] <- descriptor("path", file_key(path), path, file, c(file$path, path))
  }
  runtime_files <- audit$runtime$files %or% list()
  runtime_links <- split(runtime_files, vapply(runtime_files, `[[`, "", "logical_path"))
  if (length(runtime_links)) {
    matched <- character()
    for (i in seq_along(paths)) {
      path <- paths[[i]]
      in_audit <- intersect(path$aliases, names(runtime_links))
      if (!length(in_audit)) next
      paths[[i]]$runtime_files <- unname(do.call(c, runtime_links[in_audit]))
      matched <- union(matched, in_audit)
    }
    for (logical_path in setdiff(names(runtime_links), matched)) {
      relative <- policy_project_path(logical_path, audit$root)
      targets <- runtime_links[[logical_path]]
      path <- descriptor("path", file_key(logical_path), logical_path, targets[[1L]],
                         c(logical_path, relative))
      path$runtime_files <- targets
      paths[[length(paths) + 1L]] <- path
    }
  }
  c(scripts, definitions, paths)
}

select_context_targets <- function(target, inventory) {
  prefix <- regmatches(target, regexec("^(script|function|path):(.+)$", target))[[1L]]
  if (length(prefix)) {
    matched <- Filter(function(item) {
      identical(item$type, prefix[[2L]]) && identical(item$key, prefix[[3L]])
    }, inventory)
  } else {
    query <- sub("^(\\./)+", "", target)
    matched <- Filter(function(item) {
      query %in% item$aliases || identical(item$key, query)
    }, inventory)
  }
  keys <- vapply(matched, function(item) key_components(item$type, item$key), "")
  unname(matched[order(enc2utf8(keys), method = "radix")])
}

context_owner_index <- function(audit) {
  definitions <- split(audit$definitions, vapply(audit$definitions, `[[`, "", "script"))
  before_or_at <- function(line, column, other_line, other_column) {
    line < other_line || (line == other_line && column <= other_column)
  }
  owners <- list()
  for (io in audit$io) {
    site <- io$location
    for (definition in definitions[[io$script]]) {
      span <- definition$location
      if (before_or_at(span$line, span$column, site$line, site$column) &&
          before_or_at(site$end_line, site$end_column, span$end_line, span$end_column)) {
        # Definitions are recorded outer before inner in source order.
        owners[[io$id]] <- definition$key
      }
    }
  }
  owners
}

context_relations <- function(graph, id, direction) {
  if (!exists(id, graph$nodes, inherits = FALSE)) return(list(nodes = list(), edges = list()))
  reached <- walk_impact(graph, id, direction, length(graph$nodes), "head", with_paths = FALSE)$reached
  ids <- vapply(reached, `[[`, "", "id")
  edges <- sort(unique(traversal_edges(graph, ids, direction)), method = "radix")
  list(nodes = reached[-1L], edges = graph$edges[edges])
}

context_scope <- function(audit, target, owners) {
  if (target$type == "script") {
    return(Filter(function(io) identical(io$script, target$record$path), audit$io))
  }
  if (target$type == "function") {
    return(Filter(function(io) identical(owners[[io$id]], target$key), audit$io))
  }
  file_ids <- vapply(Filter(function(file) identical(file$key, target$key), audit$graph$files),
                    `[[`, "", "id")
  accesses <- Filter(function(access) isTRUE(access$file_id %in% file_ids), audit$graph$accesses)
  io_ids <- vapply(accesses, `[[`, "", "io_id")
  Filter(function(io) io$id %in% io_ids, audit$io)
}

context_writers <- function(audit, target, scope) {
  files <- context_index(audit$graph$files, "id")
  io <- context_index(audit$io, "id")
  writes <- Filter(function(access) {
    identical(access$operation, "write") && !is.null(access$file_id) &&
      !identical(files[[access$file_id]]$identity, "unresolved")
  }, audit$graph$accesses)
  scoped_ids <- if (target$type == "path") character() else vapply(scope, `[[`, "", "id")
  static_files <- if (target$type == "path") {
    names(Filter(function(file) identical(file$key, target$key), files))
  } else {
    vapply(Filter(function(access) access$io_id %in% scoped_ids, writes), `[[`, "", "file_id")
  }
  selected <- Filter(function(access) {
    access$file_id %in% static_files && !access$io_id %in% scoped_ids
  }, writes)
  candidates <- lapply(selected, function(access) {
    list(
      file_key = files[[access$file_id]]$key, io_key = io[[access$io_id]]$key,
      script = access$script, location = io[[access$io_id]]$location,
      contributes = access$contributes, reason = access$reason
    )
  })
  runtime_ids <- vapply(target$runtime_files, `[[`, "", "id")
  operations <- context_index(audit$runtime$operations, "id")
  known_paths <- vapply(files[unique(static_files)], `[[`, "", "match_path")
  runtime_files <- context_index(audit$runtime$files, "id")
  known_runtime <- names(Filter(function(file) file$logical_path %in% known_paths, runtime_files))
  owned <- function(version) {
    operation <- operations[[version$operation_id]]
    (target$type == "script" && identical(operation$source$path, target$record$path)) ||
      any(unlist(operation$source$static_io_ids) %in% scoped_ids)
  }
  observed_versions <- Filter(function(version) !is.null(version$operation_id), audit$runtime$versions)
  known_runtime <- union(known_runtime, vapply(Filter(owned, observed_versions), `[[`, "", "file_id"))
  relevant_runtime <- union(runtime_ids, known_runtime)
  observed <- Filter(function(version) {
    version$file_id %in% relevant_runtime && !owned(version)
  }, observed_versions)
  list(
    candidates = candidates,
    observed = lapply(observed, function(version) {
      list(file = runtime_files[[version$file_id]], version = version,
           operation = operations[[version$operation_id]])
    })
  )
}

context_findings <- function(audit, target, scope, nodes) {
  node_keys <- function(type) {
    vapply(Filter(function(node) identical(node$type, type), nodes), `[[`, "", "key")
  }
  script_keys <- node_keys("script")
  if (target$type == "script") script_keys <- c(script_keys, target$key)
  definitions <- c(node_keys("definition"), if (target$type == "function") target$key)
  paths <- c(node_keys("file"), if (target$type == "path") target$key)
  scripts <- vapply(Filter(function(script) {
    script$key %in% script_keys
  }, audit$scripts), `[[`, "", "path")
  operation_keys <- node_keys("io")
  io <- vapply(Filter(function(io) io$key %in% operation_keys, audit$io), `[[`, "", "id")
  io <- union(io, vapply(scope, `[[`, "", "id"))
  graph_files <- Filter(function(file) file$key %in% paths, audit$graph$files)
  logical_paths <- vapply(graph_files, `[[`, "", "match_path")
  runtime_operations <- vapply(Filter(function(operation) {
    isTRUE(operation$source$path %in% scripts) ||
      any(unlist(operation$source$static_io_ids) %in% io)
  }, audit$runtime$operations), `[[`, "", "id")
  observed_files <- Filter(function(file) file$logical_path %in% logical_paths, audit$runtime$files)
  observed_file_ids <- vapply(c(target$runtime_files, observed_files), `[[`, "", "id")
  files <- c(vapply(graph_files, `[[`, "", "id"),
             observed_file_ids)
  observed_reads <- Filter(function(dependency) {
    dependency$file_id %in% observed_file_ids || dependency$operation_id %in% runtime_operations
  }, audit$runtime$dependencies %or% list())
  classes <- Filter(function(group) {
    any(vapply(group$members, function(member) {
      member$key %in% definitions || member$script %in% scripts
    }, logical(1)))
  }, audit$equivalence$classes %or% list())
  class_keys <- vapply(classes, `[[`, "", "key")
  findings <- Filter(function(finding) {
    any(unlist(finding$scripts) %in% scripts) ||
      any(unlist(finding$definition_keys) %in% definitions) ||
      any(unlist(finding$io_ids) %in% io) ||
      any(unlist(finding$file_ids) %in% files) ||
      any(unlist(finding$operation_ids) %in% runtime_operations) ||
      isTRUE(finding$equivalence_key %in% class_keys)
  }, audit$findings)
  unresolved_ids <- unlist(audit$graph$unresolved_io_ids, use.names = FALSE)
  unresolved <- lapply(which(vapply(audit$io, `[[`, "", "id") %in% intersect(io, unresolved_ids)), function(i) {
    record <- audit$io[[i]]
    list(
      key = record$key, script = record$script, location = record$location,
      reason = record$path$reason, alternatives = record$path$unresolved,
      resolves_with = list(input = "value", pointer = paste0("/io/", i - 1L, "/path"))
    )
  })
  list(
    io = Filter(function(record) record$id %in% io, audit$io),
    observed_dependencies = observed_reads,
    findings = findings, equivalence = classes, unresolved = unresolved,
    required_inputs = unique(Filter(Negate(is.null), lapply(c(findings, unresolved), `[[`, "resolves_with")))
  )
}

#' Look up an entity and its surrounding audit evidence
#'
#' @param target Script path, function name or file path. Use
#'   \code{type:key} to select one candidate by type and key.
#' @param audit Audit list or saved JSON path. By default scan the current directory.
#' @returns A deterministic context document with candidate selection or evidence.
#' @export
context_audit <- function(target, audit = NULL) {
  if (!is.character(target) || length(target) != 1L || is.na(target) || !nzchar(target)) {
    stop("target must be a nonempty string.", call. = FALSE)
  }
  if (is.null(audit)) audit <- audit_project(".")
  if (is.character(audit)) audit <- read_saved_audit(audit)
  if (!identical(audit$schema_version, .astr_audit_schema)) {
    stop("context requires audit schema ", .astr_audit_schema, ".", call. = FALSE)
  }
  matched <- select_context_targets(target, context_targets(audit))
  base <- list(schema_version = .astr_audit_schema, type = "audit_context", query = target)
  describe <- function(item) {
    item[c("type", "key", "label")]
  }
  if (length(matched) != 1L) {
    return(c(base, list(
      status = if (length(matched)) "ambiguous" else "not_found",
      candidates = lapply(matched, describe)
    )))
  }
  selected <- matched[[1L]]
  graph <- impact_graph(audit, context = TRUE)
  owners <- graph$definition_io
  scope <- context_scope(audit, selected, owners)
  graph_type <- switch(selected$type, script = "script", `function` = "definition", path = "file")
  id <- impact_node(graph_type, selected$key)
  upstream <- context_relations(graph, id, "upstream")
  downstream <- context_relations(graph, id, "downstream")
  evidence <- context_findings(audit, selected, scope, c(upstream$nodes, downstream$nodes))
  c(base, list(
    status = "resolved",
    target = c(describe(selected), list(record = selected$record)),
    upstream = upstream, downstream = downstream,
    other_writers = context_writers(audit, selected, scope)
  ), evidence)
}

context_brief <- function(result) {
  sections <- c(
    schema_version = "Schema version", type = "Document type", query = "Query", status = "Status",
    candidates = "Candidates", target = "Target",
    upstream = "Upstream", downstream = "Downstream", other_writers = "Other writers",
    io = "I/O records", observed_dependencies = "Observed read dependencies",
    findings = "Findings", equivalence = "Equivalence classes", unresolved = "Unresolved I/O",
    required_inputs = "Required inputs"
  )
  body <- unlist(lapply(names(result), function(field) {
    c(paste0("## ", sections[[field]]), "", "```json",
      json_document_text(result[[field]]),
      "```", "")
  }), use.names = FALSE)
  paste(c("# Audit context", "", body), collapse = "\n")
}

context_cli <- function(args) {
  if (!length(args) || startsWith(args[[1L]], "--")) {
    stop("context requires TARGET.", call. = FALSE)
  }
  options <- parse_audit_cli_options(args[-1L], c(
    "--root", "--audit", "--format", "--index-dir", "--limit"
  ))
  file <- options[["--audit"]]
  root <- options[["--root"]] %or% "."
  directory <- options[["--index-dir"]] %or% file.path(root, ".astr", "index")
  indexed <- is.null(file) && file.exists(file.path(directory, "base.jsonl"))
  format <- options[["--format"]] %or% if (indexed) "compact" else "json"
  if (!format %in% c("json", "brief", "compact")) {
    stop("context format must be json, brief, or compact.", call. = FALSE)
  }
  if (!is.null(file)) {
    if (format == "compact" || length(setdiff(names(options), c("--format", "--audit")))) {
      stop("A saved audit accepts only --format json or brief.", call. = FALSE)
    }
    result <- context_audit(args[[1L]], file)
  } else if (format == "compact") {
    settings <- static_cli_settings(root, options, if (indexed) file.path(root, ".astr", "cache"))
    result <- do.call(focus_audit, c(settings, list(
      target = args[[1L]], index_dir = directory,
      limit = suppressWarnings(as.numeric(options[["--limit"]] %or% 20L))
    )))
  } else {
    if (any(c("--index-dir", "--limit") %in% names(options))) {
      stop("Use --format compact with --index-dir or --limit.", call. = FALSE)
    }
    settings <- static_cli_settings(root, options, if (indexed) file.path(root, ".astr", "cache"))
    result <- context_audit(args[[1L]], do.call(audit_project, settings))
  }
  if (format == "brief") cat(context_brief(result)) else {
    write_json_document(result, "", pretty = format != "compact")
  }
  if (result$status == "resolved") 0L else 2L
}
