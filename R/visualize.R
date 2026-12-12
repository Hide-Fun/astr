read_visualization_audit <- function(audit, label) {
  file <- NULL
  if (is.character(audit) && length(audit) == 1L && !is.na(audit)) {
    file <- normalizePath(audit, winslash = "/", mustWork = TRUE)
    audit <- jsonlite::fromJSON(file, simplifyVector = FALSE)
  }
  if (is.list(audit) && identical(audit$mode, "static") &&
      identical(audit$schema_version, .astr_audit_schema) &&
      is.character(audit$root) && length(audit$root) == 1L && !is.na(audit$root) &&
      is.list(audit$scripts) && is.list(audit$io) && is.list(audit$findings) &&
      is.list(audit$graph$files) && is.list(audit$graph$accesses)) {
    return(list(audit = audit, file = file))
  }
  if (
    !is.list(audit) ||
      length(audit$schema_version) != 1L ||
      !audit$schema_version %in% c("0.4.0", "0.4.1", "0.4.2", .astr_audit_schema) ||
      !identical(audit$mode, "runtime") ||
      !is.list(audit$runtime)
  ) {
    stop(
      label,
      " must be an astr runtime audit with schema version 0.4.0, 0.4.1, 0.4.2 or 0.5.0.",
      call. = FALSE
    )
  }
  if (
    !is.character(audit$root) || length(audit$root) != 1L || is.na(audit$root)
  ) {
    stop(label, " has no project root.", call. = FALSE)
  }
  for (field in c(
    "runs",
    "operations",
    "files",
    "versions",
    "dependencies",
    "overwrites",
    "issues"
  )) {
    if (
      !is.list(audit$runtime[[field]]) || is.data.frame(audit$runtime[[field]])
    ) {
      stop(
        label,
        "$runtime$",
        field,
        " must be an array of records.",
        call. = FALSE
      )
    }
  }
  list(audit = restore_runtime_metadata(audit), file = file)
}

visualization_index <- function(records, field, label) {
  keys <- vapply(
    records,
    function(record) {
      if (!is.list(record)) {
        stop(label, " must contain records.", call. = FALSE)
      }
      value <- record[[field]]
      if (
        !is.character(value) ||
          length(value) != 1L ||
          is.na(value) ||
          !nzchar(value)
      ) {
        stop(
          label,
          " contains a missing or invalid ",
          field,
          ".",
          call. = FALSE
        )
      }
      value
    },
    ""
  )
  if (anyDuplicated(keys)) {
    stop(label, " contains duplicate ", field, " values.", call. = FALSE)
  }
  names(records) <- keys
  records
}

visualization_path <- function(path, runtime, root) {
  if (is.null(path)) {
    return(NULL)
  }
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    stop("Invalid recorded path.", call. = FALSE)
  }
  # These are recorded paths, not files to inspect on the current computer.
  for (prefix in unique(c(runtime$workspace, runtime$source_root, root))) {
    prefix <- sub("/+$", "", prefix)
    if (identical(path, prefix)) {
      return(".")
    }
    if (startsWith(path, paste0(prefix, "/"))) {
      return(substring(path, nchar(prefix) + 2L))
    }
  }
  path
}

visualization_runs <- function(audit) {
  runs <- audit$runtime$runs
  visualization_index(runs, "id", "runs")
  visualization_index(runs, "script", "runs")
  statuses <- c(
    "excluded",
    "unavailable",
    "pending",
    "running",
    "succeeded",
    "failed",
    "timed_out",
    "children_terminated",
    "launch_failed",
    "observer_failed",
    "source_changed",
    "not_run"
  )
  runs <- lapply(seq_along(runs), function(i) {
    run <- runs[[i]]
    if (length(run$status) != 1L || !run$status %in% statuses) {
      stop("Invalid recorded run status.", call. = FALSE)
    }
    seconds <- run$elapsed_seconds
    if (
      !is.null(seconds) &&
        (!is.numeric(seconds) ||
          length(seconds) != 1L ||
          is.na(seconds) ||
          !is.finite(seconds) ||
          seconds < 0)
    ) {
      stop("Invalid recorded elapsed_seconds.", call. = FALSE)
    }
    list(
      id = run$id,
      script = run$script,
      order = i,
      status = run$status,
      reason = run$reason,
      seconds = seconds,
      exitCode = run$exit_status,
      sourceMd5 = run$source_md5,
      workingDirectory = run$working_directory,
      args = run$args,
      timeout = run$timeout_seconds
    )
  })
  Filter(function(run) is.null(excluded_by(run$script, ".astr")), runs)
}

visualization_data <- function(audit, baseline = NULL, title = NULL) {
  runtime <- audit$runtime
  runs <- visualization_runs(audit)
  run_ids <- vapply(runs, `[[`, "", "id")
  recorded_run_ids <- vapply(runtime$runs, `[[`, "", "id")
  ops <- visualization_index(runtime$operations, "id", "operations")
  files <- visualization_index(runtime$files, "id", "files")
  versions <- visualization_index(runtime$versions, "id", "versions")
  reference <- function(index, id, label) {
    if (
      !is.character(id) || length(id) != 1L || is.na(id) || is.null(index[[id]])
    ) {
      stop("Missing ", label, " reference in runtime audit.", call. = FALSE)
    }
    index[[id]]
  }
  path <- function(x) visualization_path(x, runtime, audit$root)
  entry_scripts <- structure(vapply(runs, `[[`, "", "script"), names = run_ids)
  operations <- list()
  for (op in ops) {
    if (length(op$run_id) != 1L || !op$run_id %in% recorded_run_ids) {
      stop("Missing run reference in operation.", call. = FALSE)
    }
    if (!op$run_id %in% run_ids) {
      next
    }
    counted <- isTRUE(op$counts_as_access)
    opened <- op$effect %in%
      c("device_open", "stream_open") &&
      is.null(op$internal_to)
    if (!counted && !opened) {
      next
    }
    if (!op$operation %in% c("read", "write")) {
      next
    }
    site <- if (is.null(op$source$path)) op$source$caller else op$source
    source <- path(site$path)
    script <- entry_scripts[[op$run_id]]
    if (
      !is.null(source) && nzchar(source) &&
        !grepl("^[/~]|(^|/)\\.\\.?(/|$)", source) &&
        is.null(excluded_by(source, ".astr"))
    ) {
      script <- source
    }
    operations[[length(operations) + 1L]] <- list(
      id = op$id,
      runId = op$run_id,
      script = script,
      path = path(
        op$path$match_path %or% op$path$resolved_path %or% op$path$value
      ),
      scope = op$path$scope %or% "unknown",
      action = op$operation,
      resource = op$resource,
      resolved = !is.null(op$path$match_path) &&
        !identical(op$path$identity, "unresolved") &&
        is.null(op$path$reason) &&
        is.null(op$path_reason),
      counted = counted,
      status = op$status,
      effect = op$effect,
      api = op$rule,
      pathReason = op$path_reason %or% op$path$reason,
      source = source,
      line = site$location$line,
      message = op$message
    )
  }
  operation_scripts <- structure(
    lapply(operations, `[[`, "script"),
    names = vapply(operations, `[[`, "", "id")
  )
  for (version in versions) {
    reference(files, version$file_id, "file")
    if (!is.null(version$operation_id)) {
      reference(ops, version$operation_id, "write operation")
    }
  }
  edges <- list()
  for (dependency in runtime$dependencies) {
    read <- reference(ops, dependency$operation_id, "read operation")
    file <- reference(files, dependency$file_id, "file")
    candidates <- lapply(dependency$candidate_version_ids, function(id) {
      reference(versions, id, "version")
    })
    if (
      !read$run_id %in% run_ids ||
        !identical(file$scope, "workspace") ||
        !identical(read$resource, "data") ||
        !identical(read$operation, "read") ||
        !isTRUE(read$counts_as_access) ||
        !identical(read$status, "returned")
    ) {
      next
    }
    for (version in candidates) {
      if (!identical(version$file_id, file$id)) {
        stop("Dependency and version refer to different files.", call. = FALSE)
      }
      if (is.null(version$operation_id)) {
        next
      }
      write <- ops[[version$operation_id]]
      if (
        !identical(write$operation, "write") || !isTRUE(write$counts_as_access)
      ) {
        stop(
          "Version does not refer to a counted write operation.",
          call. = FALSE
        )
      }
      if (!write$run_id %in% run_ids) {
        next
      }
      from_script <- operation_scripts[[write$id]] %or% entry_scripts[[write$run_id]]
      to_script <- operation_scripts[[read$id]] %or% entry_scripts[[read$run_id]]
      if (
        identical(write$run_id, read$run_id) &&
          identical(from_script, to_script)
      ) {
        next
      }
      edges[[length(edges) + 1L]] <- list(
        from = write$run_id,
        to = read$run_id,
        fromScript = from_script,
        toScript = to_script,
        path = path(file$logical_path),
        fileId = file$id,
        writeOperation = write$id,
        readOperation = read$id,
        versionId = version$id,
        writeStatus = write$status,
        versionStatus = version$status,
        uncertain = !identical(version$status, "api_returned") ||
          !identical(write$status, "returned"),
        basis = dependency$basis
      )
    }
  }
  overwrites <- lapply(runtime$overwrites, function(overwrite) {
    op <- reference(ops, overwrite$operation_id, "overwrite operation")
    file <- reference(files, overwrite$file_id, "overwrite file")
    list(
      operationId = op$id,
      runId = op$run_id,
      path = path(file$logical_path),
      scope = file$scope,
      previousOperation = overwrite$previous_operation_id,
      previousVersion = overwrite$previous_version_id,
      versionId = overwrite$version_id,
      relation = overwrite$relation
    )
  })
  overwrites <- Filter(
    function(overwrite) overwrite$runId %in% run_ids,
    overwrites
  )
  issues <- Filter(
    function(issue) is.null(issue$run_id) || issue$run_id %in% run_ids,
    runtime$issues
  )
  before <- if (is.null(baseline)) list() else visualization_runs(baseline)
  names(before) <- vapply(before, `[[`, "", "script")
  runs <- lapply(runs, function(run) {
    run["before"] <- list(before[[run$script]])
    own <- Filter(
      function(op) {
        identical(op$runId, run$id) &&
          op$counted &&
          identical(op$scope, "workspace") &&
          identical(op$status, "returned") &&
          !is.null(op$path)
      },
      operations
    )
    run$readFiles <- length(unique(unlist(lapply(
      Filter(function(op) op$action == "read", own),
      `[[`,
      "path"
    ))))
    run$writeFiles <- length(unique(unlist(lapply(
      Filter(function(op) op$action == "write", own),
      `[[`,
      "path"
    ))))
    run$overwrites <- sum(vapply(
      overwrites,
      function(op) op$runId == run$id && op$scope == "workspace",
      logical(1)
    ))
    run$sourceComparison <- if (
      is.null(run$before) ||
        is.null(run$sourceMd5) ||
        is.null(run$before$sourceMd5)
    ) {
      "unknown"
    } else if (identical(run$sourceMd5, run$before$sourceMd5)) {
      "same"
    } else {
      "changed"
    }
    run$settingsChanged <- !is.null(run$before) &&
      !isTRUE(all.equal(
        run[c("workingDirectory", "args", "timeout")],
        run$before[c("workingDirectory", "args", "timeout")],
        check.attributes = FALSE,
        tolerance = 0
      ))
    run
  })
  list(
    formatVersion = 3L,
    title = title %or% paste0("astr \u2014 ", basename(audit$root)),
    project = basename(audit$root),
    schemaVersion = audit$schema_version,
    toolVersion = audit$tool$version,
    status = audit$status,
    coverage = audit$coverage$runtime,
    limitations = audit$coverage$limitations,
    generatedAt = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    runs = runs,
    operations = operations,
    dependencies = edges,
    overwrites = overwrites,
    network = visualization_network(runs, operations),
    issues = issues,
    baseline = !is.null(baseline),
    baselineOnly = as.list(setdiff(
      names(before),
      vapply(runs, `[[`, "", "script")
    ))
  )
}

#' Visualize a Saved Runtime Audit as Standalone HTML
#'
#' @description
#' Builds an interactive, standalone HTML document containing execution results,
#' observed file dependencies, elapsed times, recorded failure reasons, file
#' operations, and overwrite evidence. No target code is executed and no recorded
#' source, output, or log path is read. The original project and execution workspace
#' need not be available. No JavaScript build tools, network access, or web server
#' are required to generate or open the document.
#'
#' @param audit A complete static or runtime audit list, or a path to its saved JSON file. Static audits use the current schema. Runtime audits also support 0.4.0, 0.4.1 and 0.4.2.
#'
#' @param file HTML output path. Parent directories are created and an existing output is replaced. An input audit file cannot be the output.
#'
#' @param baseline An optional complete audit list or JSON path in the same mode as \code{audit}.
#'
#' @param title An optional nonempty title. The default uses the recorded project directory name.
#'
#' @details
#' Runs below \code{.git}, \code{.worktree}, or \code{.worktrees} at any depth,
#' and the root \code{.astr} directory, are omitted from display, aggregation, and
#' baseline comparisons, including when these runs occur in older saved audits.
#'
#' The network view attributes file operations to their recorded project script,
#' falling back to the entry script when no project call site is available.
#' Individual script nodes can share the same execution record. The network
#' places each script and resolved file once, with arrows from
#' files to scripts for reads and from scripts to files for writes. Repeated
#' operations share an edge while retaining every observation ID. Failed and
#' incomplete accesses, unresolved paths, and graphics-device openings are dashed;
#' opening a device is not counted as a completed file write. Unresolved paths
#' remain separate nodes. External files and source-code reads are available
#' through display controls. Isolated scripts remain in the same diagram.
#'
#' The network supports pan, zoom, search, and script, file, and edge details.
#' File nodes combine multiple versions; arrows alone do not establish which
#' writer supplied a read. File details retain recorded version candidates,
#' including failed, incomplete, and overlapping writes. These are candidates
#' because native and child-process operations may not have been observed.
#' Layouts use the existing igraph dependency and are embedded in the HTML.
#'
#' Comparisons match scripts by relative path, not run IDs. Aggregate comparisons
#' use the common scripts, while unmatched scripts remain explicit. Source MD5 and
#' recorded working directory, arguments, and timeout differences are reported;
#' this does not establish equal input data or complete execution environments.
#' Unknown elapsed times, excluded scripts, and incomplete runs retain their
#' recorded meanings. The HTML is a snapshot and does not refresh itself.
#'
#' @returns
#' The absolute output file path, invisibly.
#'
#' @export
write_visualization <- function(audit, file, baseline = NULL, title = NULL) {
  if (
    !is.character(file) ||
      length(file) != 1L ||
      is.na(file) ||
      !nzchar(file) ||
      dir.exists(file)
  ) {
    stop("file must be an HTML output path.", call. = FALSE)
  }
  if (
    !is.null(title) &&
      (!is.character(title) ||
        length(title) != 1L ||
        is.na(title) ||
        !nzchar(title))
  ) {
    stop("title must be NULL or a nonempty string.", call. = FALSE)
  }
  current <- read_visualization_audit(audit, "audit")
  previous <- if (is.null(baseline)) {
    NULL
  } else {
    read_visualization_audit(baseline, "baseline")
  }
  if (!is.null(previous) && !identical(current$audit$mode, previous$audit$mode)) {
    stop("Both audits must use the same mode.", call. = FALSE)
  }
  html <- if (identical(current$audit$mode, "static")) {
    static_visualization_html(current$audit, previous$audit, title)
  } else {
    runtime_visualization_html(current, previous, title)
  }
  write_visualization_html(html, file, c(current$file, previous$file))
}

runtime_visualization_html <- function(current, previous, title) {
  data <- visualization_data(current$audit, previous$audit, title)
  source_label <- function(x) {
    if (is.null(x$file)) {
      "R object"
    } else {
      paste(basename(dirname(x$file)), basename(x$file), sep = "/")
    }
  }
  data$sources <- list(
    audit = source_label(current),
    baseline = if (is.null(previous)) NULL else source_label(previous)
  )
  scope <- environment(write_visualization)
  source_root <- get0(".astr_package_root", envir = scope, inherits = FALSE)
  assets <- if (is.null(source_root)) {
    system.file("visualization", package = "astr", mustWork = TRUE)
  } else {
    file.path(source_root, "inst", "visualization")
  }
  read_asset <- function(name) {
    paste(
      readLines(file.path(assets, name), warn = FALSE, encoding = "UTF-8"),
      collapse = "\n"
    )
  }
  template <- read_asset("index.html")
  json <- as.character(jsonlite::toJSON(
    data,
    auto_unbox = TRUE,
    null = "null",
    na = "null",
    digits = NA
  ))
  # A JSON string must not terminate its containing HTML script element.
  json <- gsub("<", "\\u003c", json, fixed = TRUE)
  json <- gsub("&", "\\u0026", json, fixed = TRUE)
  substitute <- function(text, marker, replacement) {
    parts <- strsplit(text, marker, fixed = TRUE)[[1L]]
    if (length(parts) != 2L) {
      stop("Invalid visualization template.", call. = FALSE)
    }
    paste0(parts[[1L]], replacement, parts[[2L]])
  }
  html <- substitute(template, "@@ASTR_CSS@@", read_asset("viewer.css"))
  html <- substitute(html, "@@ASTR_JS@@", read_asset("viewer.js"))
  substitute(html, "@@ASTR_DATA@@", json)
}

write_visualization_html <- function(html, file, inputs) {
  if (
    !dir.exists(dirname(file)) && !dir.create(dirname(file), recursive = TRUE)
  ) {
    stop("Could not create the output directory.", call. = FALSE)
  }
  target <- if (file.exists(file)) {
    normalizePath(file, winslash = "/", mustWork = TRUE)
  } else {
    file.path(
      normalizePath(dirname(file), winslash = "/", mustWork = TRUE),
      basename(file)
    )
  }
  if (target %in% inputs) {
    stop("HTML output must not overwrite an input audit.", call. = FALSE)
  }
  writeLines(enc2utf8(html), file, useBytes = TRUE)
  invisible(target)
}
