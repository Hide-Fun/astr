policy_path_pattern <- "^(?:[^/\\\\:*?<>|\u0001-\u001f]+/)*[^/\\\\:*?<>|\u0001-\u001f]+/?$"

valid_policy_path <- function(path, directory = TRUE) {
  is.character(path) && length(path) == 1L && !is.na(path) &&
    grepl(policy_path_pattern, path, perl = TRUE) &&
    !any(strsplit(path, "/", fixed = TRUE)[[1L]] %in% c(".", "..")) &&
    (directory || !endsWith(path, "/"))
}

project_policy <- function(root) {
  path <- file.path(root, ".astr", "policy.json")
  if (!file.exists(path)) return(list(data = list(), hash = NULL))
  if (!is_within(normalizePath(path, winslash = "/", mustWork = TRUE), root) ||
      dir.exists(path)) {
    stop(".astr/policy.json must be a file inside the project.", call. = FALSE)
  }
  connection <- file(path, "rb")
  on.exit(close(connection), add = TRUE)
  bytes <- readBin(connection, "raw", n = file.size(path))
  input <- jsonlite::fromJSON(rawToChar(bytes), simplifyVector = FALSE)
  list(data = validate_policy(input), hash = astr_hash(list(bytes))[[1L]])
}

validate_policy <- function(input) {
  fail <- function(pointer, message) {
    stop(".astr/policy.json ", pointer, " ", message, call. = FALSE)
  }
  object <- function(value) {
    is.list(value) && !is.null(names(value)) && !anyDuplicated(names(value))
  }
  array <- function(value) is.list(value) && is.null(names(value))
  scalar <- function(value) is.character(value) && length(value) == 1L && nzchar(value)
  paths <- function(value, pointer, directory = TRUE) {
    if (!array(value) || !all(vapply(value, valid_policy_path, logical(1), directory)) ||
        anyDuplicated(value)) {
      fail(pointer, "must contain unique project-relative paths.")
    }
    unlist(value, use.names = FALSE) %or% character()
  }
  fields <- c("owners", "readonly", "layers", "allowed_flows", "targets", "entrypoints", "forbid_equivalence")
  if (!object(input) || !all(names(input) %in% fields)) {
    fail("/", "must be an object containing supported policy fields.")
  }
  for (field in intersect(c("readonly", "targets", "entrypoints"), names(input))) {
    input[[field]] <- paths(input[[field]], paste0("/", field), field != "entrypoints")
  }
  for (field in intersect(c("owners", "layers"), names(input))) {
    entries <- input[[field]]
    if (!object(entries)) fail(paste0("/", field), "must be an object.")
    for (name in names(entries)) {
      if (!nzchar(name) || (field == "owners" && !valid_policy_path(name))) {
        fail(paste0("/", field), "contains an invalid key.")
      }
      entries[[name]] <- paths(entries[[name]], paste0("/", field), field == "layers")
    }
    if (field == "layers" && anyDuplicated(unlist(entries, use.names = FALSE))) {
      fail("/layers", "assigns the same path to multiple layers.")
    }
    input[[field]] <- entries
  }
  if ("allowed_flows" %in% names(input)) {
    pairs <- input$allowed_flows
    if (!array(pairs) || anyDuplicated(pairs) || !all(vapply(pairs, function(pair) {
      object(pair) && setequal(names(pair), c("from", "to")) &&
        all(vapply(pair, scalar, logical(1))) &&
        all(unlist(pair, use.names = FALSE) %in% names(input$layers))
    }, logical(1)))) {
      fail("/allowed_flows", "must contain unique from/to objects referencing declared layers.")
    }
    input$allowed_flows <- lapply(pairs, function(pair) pair[c("from", "to")])
    if (anyDuplicated(input$allowed_flows)) fail("/allowed_flows", "contains duplicate flows.")
  }
  if ("forbid_equivalence" %in% names(input)) {
    levels <- input$forbid_equivalence
    if (!array(levels) || anyDuplicated(levels) ||
        !all(vapply(levels, scalar, logical(1))) ||
        !all(unlist(levels, use.names = FALSE) %in% c("L0", "L1", "L2"))) {
      fail("/forbid_equivalence", "must contain unique values from L0, L1 and L2.")
    }
  }
  input
}

policy_matches <- function(path, selectors) {
  if (is.null(path) || !length(selectors)) return(logical(length(selectors)))
  directories <- endsWith(selectors, "/")
  path == selectors | (directories & startsWith(path, selectors))
}

policy_selection <- function(path, selectors) {
  matches <- which(policy_matches(path, selectors))
  if (length(matches)) matches[[which.max(nchar(selectors[matches], type = "bytes"))]]
}

policy_project_path <- function(path, root) {
  prefix <- paste0(sub("/$", "", root), "/")
  if (!is.null(path) && startsWith(path, prefix)) substring(path, nchar(prefix) + 1L)
}

policy_decision <- function(violation, field) {
  if (is.null(violation)) {
    return(audit_determination(
      "undetermined", "missing_declaration", paste0(field, "_undeclared"),
      paste0("/", field), input = "policy"
    ))
  }
  audit_determination(if (violation) "holds" else "not_holds")
}

evaluate_project_policy <- function(policy, root, files, reads, writes, dependencies, scripts,
                                    report, uncertain_scripts = character(), warnings_only = FALSE) {
  # A missing declaration yields an informational undetermined result.
  # Full scans retain it. The change index needs only warning transitions.
  if (warnings_only && !length(policy$readonly) && !length(policy$owners) &&
      is.null(policy$allowed_flows)) return(invisible(NULL))
  relative <- lapply(files, function(file) policy_project_path(file$match_path, root))
  by_field <- function(accesses, field) {
    if (!length(accesses)) return(list())
    split(names(accesses), vapply(accesses, `[[`, "", field))
  }
  writers <- by_field(writes, "file_id")
  readers <- by_field(reads, "file_id")
  target_ids <- names(files)[vapply(relative, function(path) {
    any(policy_matches(path, policy$targets))
  }, logical(1))]
  for (file_id in names(writers)) {
    path <- relative[[file_id]]
    if (is.null(path)) next
    owner <- policy_selection(path, names(policy$owners))
    readonly <- any(policy_matches(path, policy$readonly))
    for (id in writers[[file_id]]) {
      report(
        "readonly_write", "Write candidate evaluated against read-only paths.",
        id, file_id, policy_decision(if (!is.null(policy$readonly)) readonly, "readonly")
      )
      if (!readonly) {
        report(
          "non_owner_writer", "Write candidate evaluated against the path's declared owners.",
          id, file_id, policy_decision(
            if (!is.null(owner)) !writes[[id]]$script %in% policy$owners[[owner]], "owners"
          )
        )
      }
    }
    if (!warnings_only) report(
      "unconsumed_output", "Output has no candidate reader and falls outside the declared targets.",
      c(writers[[file_id]], readers[[file_id]]), file_id,
      policy_decision(
        if (length(readers[[file_id]])) FALSE else if (!is.null(policy$targets)) !file_id %in% target_ids,
        "targets"
      ),
      severity = "info"
    )
  }

  if (warnings_only && is.null(policy$allowed_flows)) return(invisible(NULL))
  selectors <- unlist(policy$layers, use.names = FALSE)
  layer_names <- rep(names(policy$layers), lengths(policy$layers))
  layers <- lapply(relative, function(path) {
    index <- policy_selection(path, selectors)
    if (!is.null(index)) layer_names[[index]]
  })
  reads_by_script <- by_field(reads, "script")
  writes_by_script <- by_field(writes, "script")
  for (script in intersect(names(reads_by_script), names(writes_by_script))) {
    for (read in reads_by_script[[script]]) {
      from <- reads[[read]]$file_id
      if (is.null(relative[[from]])) next
      for (write in writes_by_script[[script]]) {
        to <- writes[[write]]$file_id
        if (is.null(relative[[to]]) || identical(from, to)) next
        origin <- layers[[from]]
        destination <- layers[[to]]
        allowed <- NULL
        field <- "layers"
        if (!is.null(origin) && !is.null(destination)) {
          field <- "allowed_flows"
          if (!is.null(policy$allowed_flows)) {
            allowed <- any(vapply(policy$allowed_flows, function(pair) {
              identical(pair$from, origin) && identical(pair$to, destination)
            }, logical(1)))
          }
        }
        report(
          "disallowed_flow", "Candidate flow from a script input to its output evaluated against policy.",
          c(read, write), c(from, to),
          policy_decision(if (!is.null(allowed)) !allowed, field)
        )
      }
    }
  }

  if (warnings_only) return(invisible(NULL))
  contributing <- policy_target_ancestors(target_ids, writes, reads, dependencies)
  for (file_id in names(writers)) {
    if (is.null(relative[[file_id]])) next
    report(
      "not_contributing_to_target", "Output falls outside the recorded dependencies of declared targets.",
      writers[[file_id]], file_id,
      policy_decision(if (!is.null(policy$targets)) !file_id %in% contributing$files, "targets"),
      severity = "info"
    )
  }
  for (script in scripts) {
    report(
      "not_contributing_to_target", "Script falls outside the recorded dependencies of declared targets.",
      character(), character(),
      policy_decision(if (!is.null(policy$targets)) !script %in% contributing$scripts, "targets"),
      subject_scripts = script, severity = "info"
    )
  }
  if (length(policy$entrypoints)) {
    known_entries <- intersect(policy$entrypoints, scripts)
    reachable <- policy_target_ancestors(
      character(), writes, reads, dependencies, entrypoints = known_entries
    )$scripts
    for (script in scripts) {
      verdict <- if (script %in% reachable) {
        audit_determination("not_holds")
      } else if (length(setdiff(policy$entrypoints, known_entries)) ||
                 any(reachable %in% uncertain_scripts)) {
        audit_determination("undetermined", "identity_unresolved",
                            "entrypoint_dependencies_unresolved", "/entrypoints", input = "policy")
      } else {
        audit_determination("holds")
      }
      report(
        "outside_entrypoint_dependencies",
        "Script evaluated against the recorded dependencies of declared entrypoints.",
        character(), character(), verdict, subject_scripts = script, severity = "info"
      )
    }
  }
}

policy_target_ancestors <- function(target_ids, writes, reads, dependencies, entrypoints = character()) {
  if (!length(target_ids) && !length(entrypoints)) return(list(files = character(), scripts = character()))
  namespaced <- function(prefix, values) {
    if (length(values)) paste0(prefix, values) else character()
  }
  script_node <- function(paths) namespaced("script:", paths)
  edges <- function(accesses, from, to) {
    cbind(
      if (from == "script") script_node(vapply(accesses, `[[`, "", "script")) else
        vapply(accesses, `[[`, "", "file_id"),
      if (to == "script") script_node(vapply(accesses, `[[`, "", "script")) else
        vapply(accesses, `[[`, "", "file_id")
    )
  }
  source_links <- Filter(function(dependency) !is.null(dependency$source_script), dependencies)
  links <- rbind(
    edges(writes, "file", "script"), edges(reads, "script", "file"),
    cbind(
      vapply(source_links, `[[`, "", "file_id"),
      script_node(vapply(source_links, `[[`, "", "source_script"))
    )
  )
  parents <- split(links[, 2L], links[, 1L])
  reachable <- frontier <- c(target_ids, script_node(entrypoints))
  while (length(frontier)) {
    frontier <- setdiff(unlist(parents[frontier], use.names = FALSE), reachable)
    reachable <- c(reachable, frontier)
  }
  list(
    files = reachable[startsWith(reachable, "file:")],
    scripts = substring(reachable[startsWith(reachable, "script:")], 8L)
  )
}
