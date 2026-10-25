.astr_version <- "0.0.9"

audit_project <- function(root = ".", include = character(), exclude = character(), max_expansions = 100L) {
  if (!is.character(root) || length(root) != 1L || is.na(root) || !dir.exists(root)) {
    stop("root must be an existing directory.", call. = FALSE)
  }
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  if (!is.numeric(max_expansions) || length(max_expansions) != 1L || is.na(max_expansions) ||
      !is.finite(max_expansions) || max_expansions < 1 || max_expansions > 10000 ||
      max_expansions != floor(max_expansions)) {
    stop("max_expansions must be an integer between 1 and 10000.", call. = FALSE)
  }
  max_expansions <- as.integer(max_expansions)
  include <- relative_spec(include, "include")
  exclude <- relative_spec(unique(c(".astr", exclude)), "exclude")
  inventory <- scan_project(root, include, exclude)
  rules <- io_rules()
  pending <- inventory$scripts
  scripts <- list()
  io <- list()
  diagnostics <- inventory$diagnostics
  seen <- character()
  while (length(pending)) {
    relative <- pending[[1L]]
    pending <- pending[-1L]
    if (relative %in% seen) next
    seen <- c(seen, relative)
    parsed <- parse_script(relative, root, rules, max_expansions)
    scripts[[length(scripts) + 1L]] <- parsed$script
    io <- c(io, parsed$io)
    diagnostics <- c(diagnostics, parsed$diagnostics)
    for (record in parsed$io) {
      if (record$resource != "code" || "quoted" %in% unlist(record$context)) next
      references <- unique(unlist(lapply(record$path$candidates, `[[`, "anchored_path")))
      for (reference in references) {
        if (!file.exists(reference)) {
          diagnostics[[length(diagnostics) + 1L]] <- diagnostic(
            "source_not_available", relative, "Referenced source does not currently exist.", record$location, record$call)
          next
        }
        physical <- normalizePath(reference, winslash = "/", mustWork = TRUE)
        if (!is_within(physical, root) || dir.exists(physical)) {
          diagnostics[[length(diagnostics) + 1L]] <- diagnostic(
            "source_not_followed", relative, "Referenced source is outside the root or is not a file.", record$location, record$call)
          next
        }
        target <- substring(physical, nchar(root) + 2L)
        if (!is.null(excluded_by(target, exclude))) {
          diagnostics[[length(diagnostics) + 1L]] <- diagnostic(
            "source_excluded", relative, "Referenced source is excluded by the scan configuration.", record$location, record$call)
        } else pending <- sort(unique(c(pending, target)), method = "radix")
      }
    }
  }
  if (length(scripts)) scripts <- scripts[order(vapply(scripts, `[[`, "", "path"), method = "radix")]
  relationships <- build_dependency_graph(io, scripts, root)
  list(schema_version = "0.4.2", tool = list(name = "astr", version = .astr_version,
       rule_version = "5", r_version = as.character(getRversion())),
       mode = "static", status = "completed", root = root,
       configuration = list(include = as.list(include), exclude = as.list(exclude),
                            working_directory = root, encoding = "UTF-8", max_expansions = max_expansions),
       files = inventory$files, scripts = unname(scripts), exclusions = inventory$exclusions,
       io = io, diagnostics = diagnostics, graph = relationships$graph, findings = relationships$findings,
       coverage = list(scope = "static_dependencies", target_code_executed = FALSE,
         runtime = "not_requested", dependency_graph = "static_candidates",
         limitations = list("Unqualified calls assume standard function bindings unless shadowed in the file.",
           "Unknown calls invalidate tracked values and the working directory.",
           "Only bounded branches, finite for loops, and pure local path helpers are interpreted.",
           "Source files are inspected independently; their bindings are not imported.",
           "Pipes, replacement assignments, and while/repeat loops remain unresolved.",
           "Expression steps and loop states are bounded; depth is capped at min(max_expansions, 50), with a conservative 1 MiB string limit.",
           "Function bindings are conservatively checked across the whole source file.",
           "File reads use UTF-8; symbolic links are not traversed by directory discovery.",
           "Graph matching uses existing realpaths or prospective paths below an existing ancestor, not inode identity; hard links and case aliases of missing paths are not unified.",
           "Graph file metadata is sampled during graph construction, separately from the initial inventory; concurrent filesystem changes are not tracked.",
           "Only potential accesses contribute to dependencies; inactive, deferred and quoted accesses remain in the report.",
           "Producer and cycle candidates do not establish execution, branch compatibility, file versions or the origin of an existing file.",
           "No known producer means none among the contributing resolved candidates; unsupported calls and paths may hide additional producers.")),
       summary = list(scripts = length(scripts),
         scripts_unparsed = sum(vapply(scripts, function(x) x$status != "parsed", logical(1))),
         io_candidates = length(io), diagnostics = length(diagnostics),
         graph_files = length(relationships$graph$files),
         dependencies = length(relationships$graph$dependencies),
         cycles = length(relationships$graph$cycles), findings = length(relationships$findings),
         warning_findings = sum(vapply(relationships$findings, function(x) x$severity == "warning", logical(1)))))
}

write_audit <- function(audit, file = "") {
  if (!is.list(audit) || !identical(audit$schema_version, "0.4.2")) {
    stop("audit must be an astr audit result with schema version 0.4.2.", call. = FALSE)
  }
  write_json_document(audit, file)
  invisible(audit)
}

write_json_document <- function(value, file) {
  text <- yyjsonr::write_json_str(value, auto_unbox = TRUE,
    num_specials = "null", str_specials = "null", pretty = TRUE, digits = -1L)
  if (identical(file, "")) {
    cat(text, "\n", sep = "")
  } else {
    if (!is.character(file) || length(file) != 1L || is.na(file)) stop("file must be a path.", call. = FALSE)
    directory <- dirname(file)
    if (!dir.exists(directory) && !dir.create(directory, recursive = TRUE)) {
      stop("Could not create the output directory.", call. = FALSE)
    }
    writeLines(text, file, useBytes = TRUE)
  }
  invisible(value)
}
