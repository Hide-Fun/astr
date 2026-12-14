#!/usr/bin/env Rscript

# Compare two trusted astr source trees against the same static inputs.
# All project code is inspected only. Edits occur only in generated fixtures.
args <- commandArgs(TRUE)
usage <- paste(
  "Rscript --vanilla tools/benchmark-agent.R OUTPUT BASE_ASTR",
  "[PROJECT SCRIPT ARTIFACT [LAUNCH_JSON]]"
)
if (!length(args) %in% c(2L, 5L, 6L)) stop(usage, call. = FALSE)
repeats <- 3L

implementation <- function(directory) {
  env <- new.env(parent = baseenv())
  env$.astr_package_root <- normalizePath(directory, mustWork = TRUE)
  files <- list.files(file.path(env$.astr_package_root, "R"), "\\.R$", full.names = TRUE)
  for (file in sort(files, method = "radix")) sys.source(file, envir = env)
  stopifnot(is.function(env$audit_project), is.function(env$check_audit))
  env
}
old <- implementation(args[[2L]])
current <- implementation(".")
implementation_hash <- function(tool) {
  root <- tool$.astr_package_root
  files <- c("exec/astr", sort(list.files(file.path(root, "R"), "\\.R$"), method = "radix"))
  files[-1L] <- file.path("R", files[-1L])
  current$astr_hash(current$key_components(files, current$astr_hash(file.path(root, files), files = TRUE)))[[1L]]
}
bytes <- function(x) {
  pretty <- !x$type %in% c("audit_focus", "compact_check")
  nchar(current$json_document_text(x, pretty), type = "bytes") + 1L
}

# Do not compare the changed tool version or cache/worker metadata.
fingerprint <- function(audit) {
  audit$meta <- audit$inputs$astr_version <- audit$tool$version <- audit$tool$rule_version <- NULL
  current$astr_hash(current$json_document_text(audit, pretty = FALSE))[[1L]]
}

fixture <- function(root, source_chains) {
  dir.create(root)
  scripts <- sprintf("script-%05d.R", seq_len(200L))
  lines <- function(i) {
    if (source_chains) {
      operations <- sprintf('saveRDS(NULL, "artifact-%05d-%05d.rds")', i, seq_len(10L))
      groups <- split(operations, (seq_along(operations) - 1L) %% 2L)
      return(c(
        if (i %% 10L != 0L) sprintf('source("%s")', scripts[[i + 1L]]),
        unlist(lapply(groups, function(x) c("if (flag) {", paste0("  ", x), "}")), use.names = FALSE)
      ))
    }
    inputs <- if (i %% 10L == 1L) sprintf("raw-%05d-%05d.rds", i, 1:5) else {
      sprintf("artifact-%05d-%05d.rds", i - 1L, 1:5)
    }
    c(sprintf('readRDS("%s")', inputs), sprintf('saveRDS(NULL, "artifact-%05d-%05d.rds")', i, 1:5))
  }
  for (i in seq_along(scripts)) writeLines(lines(i), file.path(root, scripts[[i]]))
  function(iteration) {
    if (source_chains) {
      cat(sprintf("# change %d\n", iteration), file = file.path(root, scripts[[1L]]), append = TRUE)
    } else {
      edit <- lines(5L)
      edit[[6L]] <- sprintf('saveRDS(NULL, "artifact-%05d-00001.rds")', 100L + 10L * iteration)
      writeLines(edit, file.path(root, scripts[[5L]]))
    }
  }
}

cli <- function(tool, command, status = 0L) {
  script <- file.path(tool$.astr_package_root, "exec", "astr")
  code <- system2(file.path(R.home("bin"), "Rscript"),
                  shQuote(c("--vanilla", script, command)), stdout = FALSE)
  if (!identical(code, status)) stop("Unexpected CLI exit code ", code, " for ", command[[1L]])
  invisible(code)
}

measure_case <- function(name, root = NULL, script = NULL, path = NULL, launch = NULL) {
  scratch <- tempfile("astr-agent-bench-")
  stopifnot(dir.create(scratch))
  on.exit(unlink(scratch, recursive = TRUE))
  synthetic <- name %in% c("links", "sources")
  self <- name == "self"
  if (synthetic) {
    root <- file.path(scratch, "fixture")
    edit <- fixture(root, name == "sources")
    script <- "script-00005.R"
    path <- if (name == "links") "artifact-00005-00001.rds" else "artifact-00010-00001.rds"
  }
  root <- normalizePath(root, mustWork = TRUE)
  target <- paste0("script:", script)
  before <- list(root = root, cache = file.path(scratch, "old"))
  options <- list(root = root, cache = file.path(scratch, "new"), launch = launch)
  settings <- if (self) list(include = "exec/astr", exclude = "work") else list()
  before <- c(before, settings)
  options <- c(options, settings)
  directory <- file.path(scratch, "index")
  indexed <- c(options, list(index_dir = directory))
  samples <- list()
  run_once <- function(label, fn) {
    gc()
    start <- proc.time()
    result <- fn()
    duration <- proc.time() - start
    # Include the Rscript process in CLI CPU time. Use null if this
    # platform does not report child process times.
    cpu <- sum(duration[c("user.self", "sys.self")])
    if (grepl("cli_", label, fixed = TRUE)) cpu <- cpu + sum(duration[c("user.child", "sys.child")])
    samples[[label]] <<- rbind(samples[[label]], c(wall = duration[["elapsed"]], cpu = cpu))
    result
  }
  measure <- function(label, job, n = repeats) {
    for (j in seq_len(n)) result <- run_once(label, function() job(j))
    result
  }
  # R arguments are lazy. Force the second measurement first on even
  # rounds so that neither implementation always benefits from going last.
  alternate <- function(j, previous, updated) {
    if (j %% 2L == 0L) force(updated)
    list(previous = previous, updated = updated)
  }
  message("Inspecting ", name)
  old_hash <- old_bytes <- NULL
  if (is.null(launch)) {
    reference <- measure("previous_scan_empty_cache", function(j) do.call(old$audit_project, before), 1L)
    old_hash <- fingerprint(reference)
    previous_context <- measure("previous_context_memory", function(j) old$context_audit(target, reference))
    old_bytes <- bytes(previous_context)
    baseline <- do.call(old$baseline_audit, before)
    before$baseline <- baseline
    baseline_file <- file.path(scratch, "base.json")
    old$write_json_document(baseline, baseline_file)
    rm(reference, previous_context)
    if (name == "project") {
      # The old live context command used the current working directory.
      measure("previous_cli_focus", function(j) {
        original <- setwd(root)
        on.exit(setwd(original))
        cli(old, c("context", target))
      })
    }
  }
  scan <- measure("scan_empty_cache", function(j) do.call(current$audit_project, options), 1L)
  actual_hash <- fingerprint(scan)
  if (!is.null(old_hash)) stopifnot(identical(old_hash, actual_hash))
  stopifnot(!scan$coverage$target_code_executed, identical(scan$status, "completed"))
  inputs <- current$astr_hash(current$key_components(scan$inputs$sources))[[1L]]
  unresolved <- unlist(scan$graph$unresolved_io_ids, use.names = FALSE)
  incomplete <- Filter(function(x) x$id %in% unresolved, scan$io)
  partial <- vapply(incomplete, function(x) x$path$resolution == "partial", TRUE)
  potential <- vapply(incomplete, function(x) {
    candidates <- c(x$path$candidates, x$path$unresolved, x$destination$candidates, x$destination$unresolved)
    !length(candidates) || any(vapply(candidates, function(candidate) candidate$reachability == "potential", TRUE))
  }, TRUE)
  writes <- Filter(function(x) x$contributes && x$operation == "write", scan$graph$accesses)
  info <- c(scan$summary, list(
    graph_unresolved = length(unresolved), partial_potential = sum(partial & potential),
    unresolved_potential = sum(!partial & potential), unresolved_other = sum(!potential),
    source_links = length(scan$symbols$source_links),
    resolved_sources = sum(vapply(scan$symbols$source_links, function(x) is.null(x$reason), TRUE)),
    contributing_writes = length(writes),
    distinct_outputs = length(unique(vapply(writes, function(x) x$file_id, ""))),
    reads_with_producers = sum(vapply(scan$graph$dependencies, function(x) length(x$producers) > 0L, TRUE))
  ))
  # Keep the explicit NULL to avoid writing any cache in the inspected root.
  cold <- indexed
  cold["cache"] <- list(NULL)
  first <- measure("index_without_cache", function(j) do.call(current$index_audit, cold), 1L)
  receipt <- measure("index_after_scan", function(j) do.call(current$index_audit, indexed), 1L)
  stopifnot(receipt$scripts == length(scan$scripts), identical(first$snapshot, receipt$snapshot))
  rm(scan, incomplete, writes)
  unchanged <- measure("unchanged_check", function(j) do.call(current$check_audit, c(indexed, list(changed = TRUE))))
  stopifnot(!length(unchanged$changes$scripts), unchanged$exit_code == 0L)
  context <- measure("focus_script", function(j) do.call(current$focus_audit, c(indexed, list(target = target))))
  stopifnot(context$status == "resolved")
  if (!is.null(path)) {
    artifact <- measure("focus_path", function(j) do.call(current$focus_audit, c(indexed, list(target = paste0("path:", path)))))
    stopifnot(artifact$status == "resolved")
  }
  task <- list(scripts = list(if (name == "sources") "script-00001.R" else script),
               allow_new_inputs = FALSE, allow_new_outputs = FALSE,
               allow_new_writers = FALSE)
  if (!is.null(path) && name != "sources") task$expected_outputs <- list(path)
  compact <- measure("intent_compact", function(j) {
    do.call(current$check_audit, c(indexed, list(intent = task, compact = TRUE)))
  })
  task_file <- file.path(scratch, "task.json")
  current$write_json_document(task, task_file)
  stopifnot(identical(compact$exit_code, 0L))
  cli_options <- c("--index-dir", directory, "--cache", options$cache,
                   if (self) c("--include", "exec/astr", "--exclude", "work"),
                   if (!is.null(launch)) c("--launch", launch))
  measure("cli_focus", function(j) {
    cli(current, c("context", target, "--root", root, cli_options, "--format", "compact"))
  })
  # Repeat scans without reading or populating the file-summary caches.
  # The fixed package stress case already measures two cold passes and
  # the old implementation writes a separate temporary file for each hash.
  if (!self) {
    verify_scan <- function(tool, label, declaration = NULL) {
      args <- list(root = root, cache = NULL)
      if (!is.null(declaration)) args$launch <- declaration
      check <- run_once(label, function() do.call(tool$audit_project, args))
      stopifnot(identical(fingerprint(check), actual_hash))
      invisible(TRUE)
    }
    for (j in seq_len(repeats)) {
      alternate(j, if (is.null(launch)) verify_scan(old, "previous_scan_without_cache"),
                verify_scan(current, "scan_without_cache", launch))
    }
  }
  # Compare the same edit against the same frozen base, with no timer
  # around the fixture write or around the assertions.
  parity <- list()
  codes <- list()
  for (j in seq_len(repeats)) {
    if (synthetic) edit(j)
    checks <- alternate(j,
      if (is.null(launch)) run_once("previous_check", function() do.call(old$check_audit, before)),
      run_once("changed_check", function() do.call(current$check_audit, c(indexed, list(changed = TRUE))))
    )
    prior <- checks$previous
    updated <- checks$updated
    full <- run_once("full_check", function() do.call(current$check_audit, c(indexed, list(full = TRUE))))
    stopifnot(identical(updated$warnings, full$warnings), identical(updated$changes, full$changes),
              identical(updated$exit_code, full$exit_code))
    if (is.null(launch)) {
      stopifnot(identical(updated$warnings, prior$warnings), identical(updated$exit_code, prior$exit_code))
    }
    blocking <- Filter(function(x) x$blocking, updated$warnings)
    codes <- lapply(blocking, function(x) x$code)
    if (name == "links") {
      stopifnot(length(codes) == 2L, setequal(unlist(codes), c("multiple_writer_candidates", "missing_input")))
    }
    partial_task <- do.call(current$check_audit, c(indexed, list(intent = task, compact = TRUE)))
    full_task <- do.call(current$check_audit, c(indexed, list(intent = task, compact = TRUE, full = TRUE)))
    stopifnot(identical(partial_task, full_task))
    head <- current$read_index(directory, "head")$data
    if (name == "links") stopifnot(length(head$selected) == 20L)
    parity[[j]] <- list(recomputed = length(updated$meta$nondeterministic$index$recomputed),
                        retained = length(head$selected),
                        warnings = length(updated$warnings), blocking = codes, exit_code = updated$exit_code,
                        intent = partial_task$totals, intent_exit_code = partial_task$exit_code)
  }
  # A new R process and a distinct next edit per round. Do not pre-fill
  # the changed script's summary using the R API before timing the CLI.
  for (j in seq_len(repeats)) {
    if (synthetic) edit(repeats + j)
    status <- if (name == "links") 1L else 0L
    alternate(j,
      if (is.null(launch)) run_once("previous_cli_check", function() cli(old, c(
        "check", root, "--baseline", baseline_file, "--cache", before$cache,
        if (self) c("--include", "exec/astr", "--exclude", "work")
      ), status)),
      run_once("cli_changed_check", function() cli(current, c("check", root, "--changed", cli_options), status))
    )
  }
  for (j in seq_len(repeats)) {
    if (synthetic) edit(2L * repeats + j)
    run_once("cli_compact_intent", function() cli(current, c(
      "check", root, "--intent", task_file, "--format", "compact", cli_options
    ), partial_task$exit_code))
  }
  timing <- lapply(samples, function(times) {
    wall <- unname(times[, "wall"])
    cpu <- unname(times[, "cpu"])
    list(seconds = as.list(wall), median_seconds = median(wall),
         cpu_seconds = as.list(cpu), median_cpu_seconds = median(cpu))
  })
  for (label in names(timing)) {
    x <- timing[[label]]
    message(name, " ", label, sprintf(" %.3f s (%.3f CPU)", x$median_seconds, x$median_cpu_seconds))
  }
  list(
    scenario = name, script = script, artifact = path,
    change = switch(name, links = "redirect_one_writer", sources = "comment", "none"),
    launch = !is.null(launch), launch_hash = receipt$inputs$parameters$launch_hash,
    inputs_md5 = inputs, summary = info, timing = timing,
    index_bytes = file.size(file.path(directory, "base.jsonl")),
    index_identical_with_and_without_cache = TRUE,
    normalized_audits_identical = if (!is.null(old_hash)) identical(actual_hash, old_hash),
    incremental_full_warnings_identical = TRUE, incremental_full_compact_intent_identical = TRUE,
    checks = parity, script_context_bytes = list(previous = old_bytes, compact = bytes(context)),
    focus = list(totals = context$totals, truncated = context$truncated),
    writer = if (!is.null(path)) artifact$writer$determination,
    writer_sites = if (!is.null(path)) artifact$writers,
    compact_intent = list(bytes = bytes(compact), violations = compact$totals$violations,
                          undetermined = compact$totals$undetermined, exit_code = compact$exit_code)
  )
}

result <- list(
  before = old$.astr_version, after = current$.astr_version,
  before_md5 = implementation_hash(old), after_md5 = implementation_hash(current),
  r_version = as.character(getRversion()), os = Sys.info()[["sysname"]],
  os_release = Sys.info()[["release"]], machine = Sys.info()[["machine"]],
  cpu = Sys.getenv("ASTR_BENCH_CPU", unset = NA_character_),
  target_code_executed = FALSE, target_edit_seconds = 2,
  repeats = repeats, jobs = 1L, comparison_order = list("old_first", "new_first", "old_first"),
  cases = list()
)
result$cases$links <- measure_case("links")
result$cases$sources <- measure_case("sources")
result$cases$self <- measure_case("self", old$.astr_package_root, "R/audit.R")
if (length(args) >= 5L) result$cases$project <- measure_case("project", args[[3L]], args[[4L]], args[[5L]])
if (length(args) == 6L) {
  result$cases$declared <- measure_case("declared", args[[3L]], args[[4L]], args[[5L]],
                                        normalizePath(args[[6L]], mustWork = TRUE))
}
current$write_json_document(result, args[[1L]])
