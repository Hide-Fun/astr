indexed <- function(items) {
  names(items) <- vapply(items, `[[`, "", "id")
  items
}

test_that("protected runs retain overwrites, intermediate versions, failures, and source invocations", {
  runtime_macos()
  read_events <- astr:::read_runtime_events
  read_paths <- character()
  derive <- astr:::runtime_observed_result
  derivations <- 0L
  local_mocked_bindings(
    read_runtime_events = function(file, run_ids) {
      read_paths <<- c(read_paths, file)
      read_events(file, run_ids)
    },
    runtime_observed_result = function(plan, state) {
      derivations <<- derivations + 1L
      derive(plan, state)
    },
    .package = "astr"
  )
  root <- project(list(
    "main.R" = c(
      'saveRDS(1, "shared.rds")',
      'source("helper.R")',
      'source("helper.R")'
    ),
    "helper.R" = 'saveRDS(2, "shared.rds")',
    "fail.R" = c(
      'writeLines("kept", "partial.txt")',
      'stop("planned failure")'
    ),
    "after.R" = c(
      'stopifnot(readLines("partial.txt") == "kept")',
      'x <- readRDS("shared.rds")',
      'saveRDS(x, "after.rds")'
    )
  ))
  saveRDS(0, file.path(root, "shared.rds"))
  result <- execute_fixture(
    root,
    order = c("main.R", "fail.R", "after.R", "helper.R")
  )
  expect_equal(
    vapply(result$runtime$runs, `[[`, "", "status"),
    c("succeeded", "failed", "succeeded", "succeeded")
  )
  expect_equal(readRDS(file.path(root, "shared.rds")), 0)
  expect_false(file.exists(file.path(root, "partial.txt")))
  expect_equal(readRDS(file.path(result$runtime$workspace, "after.rds")), 2)
  expect_length(result$runtime$overwrites, 4L)
  expect_equal(
    result$runtime$overwrites[[1L]]$relation,
    "preexisting_or_unobserved_origin"
  )
  expect_equal(
    result$runtime$overwrites[[3L]]$relation,
    "same_site_different_invocation"
  )
  expect_equal(
    sum(vapply(
      result$runtime$invocations,
      function(x) x$kind == "source",
      logical(1)
    )),
    2L
  )
  operations <- indexed(result$runtime$operations)
  versions <- indexed(result$runtime$versions)
  read <- Filter(
    function(x) {
      operation <- operations[[x$operation_id]]
      identical(operation$source$path, "after.R") &&
        operation$rule == "base::readRDS"
    },
    result$runtime$dependencies
  )[[1L]]
  producer <- operations[[
    versions[[read$candidate_version_ids[[1L]]]]$operation_id
  ]]
  expect_equal(producer$run_id, result$runtime$runs[[1L]]$id)
  expect_equal(producer$source$path, "helper.R")
  negative <- Filter(function(evaluation) {
    identical(evaluation$code, "write_then_readback") &&
      identical(evaluation$determination, "not_holds") &&
      read$operation_id %in% unlist(evaluation$operation_ids)
  }, result$evaluations)
  expect_length(negative, 1L)
  expect_setequal(unlist(negative[[1L]]$run_ids), c(producer$run_id, operations[[read$operation_id]]$run_id))
  expect_equal(read$basis, "ordered_R_API_observations_only")
  expect_true(result$coverage$target_code_executed)
  repeated <- Filter(function(x) identical(x$code, "repeated_source"), result$findings)
  expect_length(repeated, 1L)
  expect_identical(repeated[[1L]]$run_ids, list(result$runtime$runs[[1L]]$id))
  expect_length(result$runtime$issues, 0L)
  expect_true(all(file.exists(vapply(
    result$runtime$runs,
    `[[`,
    "",
    "stdout_file"
  ))))
  expect_equal(
    basename(read_paths),
    paste0(vapply(result$runtime$runs, `[[`, "", "id"), ".events.jsonl")
  )
  expect_equal(derivations, 1L + length(result$runtime$runs))
  expect_false(any(file.exists(read_paths)))
  events <- read_events(
    result$runtime$events_file,
    vapply(result$runtime$runs, `[[`, "", "id")
  )$events
  records <- astr:::runtime_records(events)
  graph <- astr:::runtime_dependencies(
    events,
    records$operations,
    result$runtime$workspace,
    root
  )
  expect_equal(result$runtime$operations, unname(records$operations))
  expect_equal(result$runtime[names(graph)], graph)
  saved <- jsonlite::fromJSON(
    file.path(dirname(result$runtime$workspace), "audit.json"),
    simplifyVector = FALSE
  )
  expect_equal(saved$summary$observed_overwrites, 4L)
  expect_identical(
    paste(
      readLines(
        file.path(dirname(result$runtime$workspace), "audit.json"),
        warn = FALSE,
        encoding = "UTF-8"
      ),
      collapse = "\n"
    ),
    paste(capture.output(write_audit(result)), collapse = "\n")
  )
  expect_error(
    run_audit(plan_audit(root), dirname(result$runtime$workspace)),
    "new or empty"
  )
})

test_that("non-ASCII project filenames survive the protected working copy", {
  runtime_macos()
  root <- project(list(
    "入力/測定.txt" = "value",
    "入力/標本.txt" = "other",
    "解析.R" = 'writeLines(readLines("入力/測定.txt"), "結果.txt")'
  ))
  result <- execute_fixture(root)
  expect_equal(result$runtime$runs[[1L]]$status, "succeeded")
  expect_equal(
    readLines(file.path(result$runtime$workspace, "結果.txt")),
    "value"
  )
  expect_false(file.exists(file.path(root, "結果.txt")))
})

test_that("commandArgs identifies the entry script while preserving trailing arguments", {
  runtime_macos()
  root <- project(list(
    "project.marker" = "test",
    "scripts/解析 step.R" = c(
      'argv <- commandArgs()',
      'stopifnot(identical(argv, base::commandArgs()))',
      'prefix <- argv[seq_len(match("--args", argv, length(argv) + 1L) - 1L)]',
      'entry <- normalizePath(sub("^--file=", "", grep("^--file=", prefix, value = TRUE)), mustWork = TRUE)',
      'root <- dirname(dirname(entry))',
      'stopifnot(file.exists(file.path(root, "project.marker")))',
      'source(file.path(dirname(entry), "helper.R"))',
      'saveRDS(list(entry = entry, argv = argv, args = commandArgs(TRUE), helper = helper_value), "observed.rds")'
    ),
    "scripts/helper.R" = c(
      'stopifnot(identical(commandArgs(), argv))',
      'helper_value <- 17'
    )
  ))
  dir.create(file.path(root, "run from"))
  args <- c("alpha space", "--file=user-value", "日本語", "--args", "")
  result <- execute_fixture(
    root,
    skip = "scripts/helper.R",
    settings = list(
      "scripts/解析 step.R" = list(working_directory = "run from", args = args)
    )
  )
  expect_equal(result$runtime$runs[[1L]]$status, "succeeded")
  observed <- readRDS(file.path(
    result$runtime$workspace,
    "run from",
    "observed.rds"
  ))
  expect_equal(
    observed$entry,
    file.path(result$runtime$workspace, "scripts", "解析 step.R")
  )
  expect_equal(observed$args, args)
  expect_equal(observed$helper, 17)
  expect_false(any(grepl("worker.R", observed$argv, fixed = TRUE)))
  expect_false(file.exists(file.path(root, "run from", "observed.rds")))
  expect_length(result$runtime$issues, 0L)
})

test_that("supplied promises, local source environments, chdir, load and save retain their behavior", {
  runtime_macos()
  root <- project(list(
    "main.R" = c(
      'hits <- 0L',
      'saveRDS({hits <- hits + 1L; 3}, {hits <- hits + 1L; "once.rds"})',
      'stopifnot(hits == 2L)',
      'try(writeLines(stop("before path"), {hits <- hits + 1L; "not-forced.txt"}), silent = TRUE)',
      'stopifnot(hits == 2L)',
      'f <- function() {source("sub/helper.R", local = TRUE, chdir = TRUE); local_value}',
      'stopifnot(f() == 9, !exists("local_value"))',
      'g <- function() {load("input.RData"); save(input_value, file = "saved.RData"); input_value}',
      'stopifnot(g() == 17, !exists("input_value"))',
      'stopifnot(identical(commandArgs(trailingOnly = TRUE), c("alpha space", "--flag")))',
      'cat("target stdout\\n")'
    ),
    "sub/helper.R" = c('local_value <- 9', 'saveRDS(local_value, "local.rds")')
  ))
  input_value <- 17
  save(input_value, file = file.path(root, "input.RData"))
  result <- execute_fixture(
    root,
    skip = "sub/helper.R",
    settings = list(main.R = list(args = c("alpha space", "--flag")))
  )
  expect_equal(result$runtime$runs[[1L]]$status, "succeeded")
  expect_equal(result$runtime$runs[[2L]]$status, "excluded")
  expect_equal(
    readRDS(file.path(result$runtime$workspace, "sub", "local.rds")),
    9
  )
  expect_false(file.exists(file.path(
    result$runtime$workspace,
    "not-forced.txt"
  )))
  failure <- Filter(
    function(x) x$rule == "base::writeLines" && x$status == "failed",
    result$runtime$operations
  )[[1L]]
  expect_null(failure$path)
  expect_equal(failure$path_reason, "path_argument_not_forced_or_omitted")
  expect_match(
    paste(readLines(result$runtime$runs[[1L]]$stdout_file), collapse = "\n"),
    "target stdout"
  )
  output <- new.env(parent = emptyenv())
  load(file.path(result$runtime$workspace, "saved.RData"), envir = output)
  expect_equal(output$input_value, 17)
})

test_that("entry on.exit matches Rscript without changing function cleanup or source locations", {
  runtime_macos()
  entry <- c(
    'dir.create("temporary")',
    'on.exit(unlink("temporary", recursive = TRUE), add = TRUE)',
    'base::on.exit(writeLines("unexpected", "top-cleanup.txt"), add = TRUE)',
    'cleanup <- base::on.exit',
    'cleanup(writeLines("unexpected", "alias-cleanup.txt"), add = TRUE)',
    'writeLines(c(">test", "ACGT"), "temporary/input.fasta")',
    'stopifnot(readLines("temporary/input.fasta")[[2L]] == "ACGT")',
    'f <- function(fail = FALSE) {',
    '  on.exit(cat("first\\n", file = "function-cleanup.txt", append = TRUE))',
    '  on.exit(cat("last\\n", file = "function-cleanup.txt", append = TRUE), add = TRUE)',
    '  on.exit(cat("before\\n", file = "function-cleanup.txt", append = TRUE), add = TRUE, after = FALSE)',
    '  cat("body\\n", file = "function-cleanup.txt", append = TRUE)',
    '  if (fail) stop("function failure")',
    '}',
    'f()',
    'try(f(TRUE), silent = TRUE)',
    'on.exit <- tryCatch <- function(...) stop("shadowed function")',
    'writeLines("finished", "finished.txt")'
  )
  root <- project(list(
    "main.R" = entry,
    "fail.R" = c(entry, 'stop("entry failure")')
  ))
  result <- execute_fixture(root, order = c("main.R", "fail.R"))
  expect_equal(
    vapply(result$runtime$runs, `[[`, "", "status"),
    c("succeeded", "failed")
  )
  expect_equal(result$runtime$runs[[2L]]$reason, "entry failure")
  workspace <- result$runtime$workspace
  expect_equal(
    readLines(file.path(workspace, "temporary/input.fasta")),
    c(">test", "ACGT")
  )
  expect_false(file.exists(file.path(workspace, "top-cleanup.txt")))
  expect_false(file.exists(file.path(workspace, "alias-cleanup.txt")))
  expect_equal(
    readLines(file.path(workspace, "function-cleanup.txt")),
    rep(c("body", "before", "first", "last"), 4L)
  )
  write <- Filter(
    function(x) {
      identical(x$path$value, "temporary/input.fasta") &&
        x$run_id == result$runtime$runs[[1L]]$id &&
        x$operation == "write"
    },
    result$runtime$operations
  )[[1L]]
  expect_equal(write$source$path, "main.R")
  expect_equal(write$source$location$line, 6L)
  expect_equal(write$source$match, "unique")
  expect_length(result$runtime$issues, 0L)
})

test_that("internal table writes, shadowed names and uncalled functions are not extra writes", {
  runtime_macos()
  root <- project(list(
    "main.R" = c(
      'unused <- function() saveRDS(1, "unused.rds")',
      'readRDS <- function(file) 42',
      'stopifnot(readRDS("not-a-file") == 42)',
      'write.csv(data.frame(a = 1:2), "table.csv", row.names = FALSE)'
    )
  ))
  result <- execute_fixture(root)
  expect_equal(result$runtime$runs[[1L]]$status, "succeeded")
  writes <- Filter(
    function(x) x$operation == "write" && x$counts_as_access,
    result$runtime$operations
  )
  expect_length(writes, 1L)
  expect_equal(writes[[1L]]$rule, "utils::write.table")
  internal <- Filter(
    function(x) x$rule == "base::writeLines",
    result$runtime$operations
  )[[1L]]
  expect_equal(internal$internal_to, writes[[1L]]$id)
  expect_false(internal$counts_as_access)
  expect_false(any(vapply(
    result$runtime$operations,
    function(x) x$rule == "base::readRDS",
    logical(1)
  )))
  unused <- Filter(
    function(x) identical(x$path$literal, "unused.rds"),
    result$io
  )[[1L]]
  expect_equal(unused$execution, "not_observed")
  expect_length(unused$runtime_operation_ids, 0L)
  csv <- Filter(function(x) x$rule == "utils::write.csv", result$io)[[1L]]
  expect_equal(csv$execution, "observed_call")
})

test_that("failed writes and working-directory changes do not become successful overwrites", {
  runtime_macos()
  root <- project(list(
    "main.R" = c(
      'try(saveRDS(1, "absent/failed.rds"), silent = TRUE)',
      'saveRDS({setwd("sub"); 2}, "moved.rds")'
    )
  ))
  dir.create(file.path(root, "sub"))
  result <- execute_fixture(root)
  expect_equal(result$runtime$runs[[1L]]$status, "succeeded")
  expect_length(result$runtime$overwrites, 0L)
  failed <- Filter(
    function(x) x$status == "failed",
    result$runtime$operations
  )[[1L]]
  expect_equal(failed$rule, "base::saveRDS")
  expect_true(
    "failed_write_state_uncertain" %in%
      vapply(result$runtime$versions, `[[`, "", "status")
  )
  moved <- Filter(
    function(x) identical(x$path$value, "moved.rds"),
    result$runtime$operations
  )[[1L]]
  expect_equal(moved$path_reason, "working_directory_changed_during_operation")
  expect_equal(
    readRDS(file.path(result$runtime$workspace, "sub", "moved.rds")),
    2
  )
  expect_false(file.exists(file.path(root, "sub", "moved.rds")))
})

test_that("OS write protection covers absolute original paths and inherited child processes", {
  runtime_macos()
  root <- project(list("original.txt" = "unchanged"))
  original <- file.path(root, "original.txt")
  command <- paste("echo child >", shQuote(original))
  code <- c(
    sprintf(
      'try(writeLines("R write", %s), silent = TRUE)',
      dQuote(original, q = FALSE)
    ),
    sprintf(
      'status <- system2("/bin/sh", c("-c", shQuote(%s)))',
      dQuote(command, q = FALSE)
    ),
    'stopifnot(status != 0)',
    'journal <- file.path(dirname(getwd()), "events.jsonl")',
    'stopifnot(inherits(try(writeLines("replace journal", journal), silent = TRUE), "try-error"))'
  )
  writeLines(code, file.path(root, "main.R"))
  result <- execute_fixture(root)
  expect_equal(result$runtime$runs[[1L]]$status, "succeeded")
  expect_equal(readLines(original), "unchanged")
  operation <- Filter(
    function(x) x$rule == "base::writeLines" && is.null(x$internal_to),
    result$runtime$operations
  )[[1L]]
  expect_equal(operation$status, "failed")
  expect_equal(operation$path$scope, "external")
  expect_length(result$runtime$overwrites, 0L)
  expect_length(result$runtime$issues, 0L)
})

test_that("timeouts stop descendants and continue with the next entry", {
  runtime_macos()
  root <- project(list(
    "a-timeout.R" = c(
      'system2("/bin/sleep", "30", wait = FALSE)',
      'Sys.sleep(30)'
    ),
    "b-next.R" = 'writeLines("done", "after.txt")'
  ))
  result <- execute_fixture(root, timeout = 1.5)
  expect_equal(
    vapply(result$runtime$runs, `[[`, "", "status"),
    c("timed_out", "succeeded")
  )
  first <- result$runtime$runs[[1L]]
  expect_true(length(first$descendants_terminated) >= 1L)
  expect_equal(first$cleanup, "process_group_and_known_descendants_stopped")
  expect_lt(first$elapsed_seconds, 10)
  expect_equal(
    readLines(file.path(result$runtime$workspace, "after.txt")),
    "done"
  )
  expect_false(any(vapply(
    unlist(first$descendants_terminated),
    function(pid) {
      tryCatch(
        ps::ps_is_running(ps::ps_handle(pid)) &&
          !ps::ps_status(ps::ps_handle(pid)) %in% c("zombie", "dead"),
        error = function(e) FALSE
      )
    },
    logical(1)
  )))
})

test_that("background work stopped at entry exit is reported separately", {
  runtime_macos()
  root <- project(list("main.R" = 'system2("/bin/sleep", "30", wait = FALSE)'))
  result <- execute_fixture(root)
  expect_equal(result$runtime$runs[[1L]]$status, "children_terminated")
  expect_true(length(result$runtime$runs[[1L]]$descendants_terminated) >= 1L)
  expect_equal(result$coverage$runtime, "partial")
})

test_that("explicit quit preserves exit status and shutdown behavior without stopping later entries", {
  runtime_macos()
  root <- project(list(
    "a-success.R" = c(
      '.Last <- function() writeLines("shutdown", "last.txt")',
      'saveRDS(1, "before.rds")',
      'q(save = "no", status = 0L)',
      'stop("not reached")'
    ),
    "b-failure.R" = c(
      '.Last <- function() writeLines("unexpected", "unexpected.txt")',
      'base::quit(save = "no", status = 7L, runLast = FALSE)',
      'stop("not reached")'
    ),
    "c-cancelled.R" = c(
      'try(quit(save = "invalid"), silent = TRUE)',
      'writeLines("continued", "cancelled.txt")'
    ),
    "d-after.R" = 'writeLines("after", "after.txt")'
  ))
  result <- execute_fixture(root)
  expect_equal(
    vapply(result$runtime$runs, `[[`, "", "status"),
    c("succeeded", "failed", "succeeded", "succeeded")
  )
  expect_equal(
    vapply(result$runtime$runs, `[[`, 0L, "exit_status"),
    c(0L, 7L, 0L, 0L)
  )
  expect_equal(result$runtime$runs[[1L]]$reason, "target_called_quit")
  expect_equal(result$runtime$runs[[2L]]$reason, "target_called_quit")
  expect_equal(
    readLines(file.path(result$runtime$workspace, "last.txt")),
    "shutdown"
  )
  expect_false(file.exists(file.path(
    result$runtime$workspace,
    "unexpected.txt"
  )))
  expect_equal(
    readLines(file.path(result$runtime$workspace, "cancelled.txt")),
    "continued"
  )
  expect_equal(
    readLines(file.path(result$runtime$workspace, "after.txt")),
    "after"
  )
  expect_equal(result$status, "completed")
  expect_equal(result$coverage$runtime, "partial")
  expect_length(result$runtime$issues, 0L)
  events <- astr:::read_runtime_events(
    result$runtime$events_file,
    vapply(result$runtime$runs, `[[`, "", "id")
  )$events
  expect_true(astr:::runtime_exit_requested(
    events,
    result$runtime$runs[[1L]]$id
  ))
  expect_false(astr:::runtime_exit_requested(
    events,
    result$runtime$runs[[3L]]$id
  ))
})

test_that("observer failure stops later entries and launch failure is distinct", {
  runtime_macos()
  root <- project(list(
    "a-break.R" = c(
      'unlockBinding("readRDS", baseenv())',
      'assign("readRDS", function(...) NULL, baseenv())',
      'lockBinding("readRDS", baseenv())'
    ),
    "b-next.R" = 'writeLines("must not run", "unexpected.txt")'
  ))
  result <- execute_fixture(root)
  expect_equal(
    vapply(result$runtime$runs, `[[`, "", "status"),
    c("observer_failed", "not_run")
  )
  expect_equal(result$status, "partial")
  expect_false(file.exists(file.path(
    result$runtime$workspace,
    "unexpected.txt"
  )))
  failed <- execute_fixture(
    project(list("main.R" = 'stop("not reached")')),
    rscript = "/usr/bin/false"
  )
  expect_equal(failed$runtime$runs[[1L]]$status, "launch_failed")
  expect_false(failed$coverage$target_code_executed)
})

test_that("changed source requires replanning and changed workspace entries are not silently run", {
  runtime_macos()
  root <- project(list("main.R" = 'writeLines("old", "result.txt")'))
  plan <- plan_audit(root)
  writeLines('writeLines("new", "result.txt")', file.path(root, "main.R"))
  destination <- tempfile("astr-stale-plan-")
  expect_error(run_audit(plan, destination), "Planned source changed")
  expect_false(dir.exists(destination))
  changed <- project(list(
    "a.R" = 'writeLines("stop(1)", "b.R")',
    "b.R" = 'writeLines("original", "result.txt")'
  ))
  result <- execute_fixture(changed, order = c("a.R", "b.R"))
  expect_equal(
    vapply(result$runtime$runs, `[[`, "", "status"),
    c("succeeded", "source_changed")
  )
  expect_false(file.exists(file.path(result$runtime$workspace, "result.txt")))
  expect_equal(
    readLines(file.path(changed, "b.R")),
    'writeLines("original", "result.txt")'
  )
})

test_that("runtime argument values are not dumped into the event journal", {
  runtime_macos()
  root <- project(list(
    "main.R" = c(
      'value <- paste0("private-", "test-", 12345L)',
      'do.call(base::saveRDS, list(object = value, file = "value.rds"))'
    )
  ))
  result <- execute_fixture(root)
  expect_equal(result$runtime$runs[[1L]]$status, "succeeded")
  expect_equal(
    readRDS(file.path(result$runtime$workspace, "value.rds")),
    "private-test-12345"
  )
  text <- paste(readLines(result$runtime$events_file), collapse = "\n")
  expect_false(grepl("private-test-12345", text, fixed = TRUE))
  expect_null(result$runtime$operations[[1L]]$call)
})

test_that("missing source references do not misattribute a nested operation to its caller", {
  runtime_macos()
  root <- project(list(
    "main.R" = 'source("helper.R", keep.source = FALSE)',
    "helper.R" = 'saveRDS(1, "value.rds")'
  ))
  result <- execute_fixture(root, skip = "helper.R")
  operation <- Filter(
    function(x) x$rule == "base::saveRDS",
    result$runtime$operations
  )[[1L]]
  expect_null(operation$source$path)
  expect_null(operation$source$location)
  expect_equal(operation$source$caller$path, "main.R")
  expect_equal(operation$source$match, "none")
})

test_that("runtime findings distinguish observed versions and optionally hash outputs", {
  runtime_macos()
  root <- project(list("history.R" = c(
    'writeLines("overwritten", "dead.txt")',
    'writeLines("shared bytes", "dead.txt")',
    'readLines("dead.txt")',
    'readLines("dead.txt")',
    'writeLines("shared bytes", "other.txt")'
  )))
  plan <- plan_audit(root)
  first <- run_audit(plan, tempfile("astr-no-hashes-"))
  finding <- function(result, code, determination) Filter(function(x) {
    identical(x$code, code) && identical(x$determination, determination)
  }, result$findings)
  expect_false(first$inputs$parameters$hash_outputs)
  expect_length(finding(first, "redundant_read", "holds"), 1L)
  expect_length(finding(first, "write_then_readback", "holds"), 1L)
  expect_length(finding(first, "dead_write", "holds"), 1L)
  expect_length(finding(first, "dead_write", "undetermined"), 1L)
  negative <- finding(list(findings = first$evaluations), "dead_write", "not_holds")
  expect_length(negative, 1L)
  expect_length(negative[[1L]]$operation_ids, 3L)
  expect_length(finding(first, "dead_write", "not_holds"), 0L)
  absent <- finding(first, "duplicate_artifact", "undetermined")[[1L]]
  expect_identical(absent$blocking[[1L]]$kind, "hash_not_computed")
  expect_identical(absent$resolves_with$pointer, "/--hash-outputs")
  plan_file <- tempfile(fileext = ".json")
  output <- tempfile("astr-hashes-")
  write_plan(plan, plan_file)
  expect_identical(astr_cli(c("run", plan_file, "--hash-outputs", "--output-dir", output)), 0L)
  second <- read_saved_audit(file.path(output, "audit.json"))
  expect_true(second$inputs$parameters$hash_outputs)
  duplicate <- finding(second, "duplicate_artifact", "holds")[[1L]]
  expect_null(names(duplicate$operation_ids))
  expect_null(names(duplicate$version_ids))
  expect_length(duplicate$version_ids, 2L)
  expect_length(duplicate$run_ids, 1L)
  versions <- indexed(second$runtime$versions)
  expect_length(unique(vapply(versions[unlist(duplicate$version_ids)], `[[`, "", "output_hash")), 1L)
  context <- context_audit("dead.txt", second)
  expect_length(context$other_writers$observed, 2L)
  expect_length(context$observed_dependencies, 2L)
  expect_true("duplicate_artifact" %in% vapply(context$findings, `[[`, "", "code"))
})

test_that("saved runtime facts are byte-identical across equivalent executions", {
  runtime_macos()
  root <- project(list("main.R" = c(
    'writeLines("same content", "out.txt")',
    'stopifnot(identical(readLines("out.txt"), "same content"))'
  ), "other.R" = "invisible(NULL)"))
  plan <- plan_audit(root)
  discover <- scan_project
  local_mocked_bindings(scan_project = function(...) {
    result <- discover(...)
    result$scripts <- rev(result$scripts)
    result
  }, .package = "astr")
  reversed <- plan_audit(root)
  expect_identical(reversed, plan)
  outputs <- c(tempfile("astr-repeat-a-"), tempfile("astr-repeat-b-"))
  results <- Map(function(input, output) run_audit(input, output, hash_outputs = TRUE),
                 list(plan, reversed), outputs)
  saved <- lapply(file.path(outputs, "audit.json"), jsonlite::fromJSON, simplifyVector = FALSE)
  for (i in seq_along(saved)) {
    expect_identical(saved[[i]]$runtime$workspace, "{output_dir}/workspace")
    restored <- restore_runtime_metadata(saved[[i]])
    expect_equal(restored$runtime, results[[i]]$runtime)
  }
  comparable <- lapply(saved, function(audit) {
    audit$meta$nondeterministic <- NULL
    json_document_text(audit)
  })
  expect_identical(comparable[[1L]], comparable[[2L]])
  expect_equal(read_visualization_audit(file.path(outputs[[1L]], "audit.json"), "audit")$audit$runtime$runs[[1L]]$elapsed_seconds,
               results[[1L]]$runtime$runs[[1L]]$elapsed_seconds)
  main <- file.path(root, "main.R")
  writeLines(c("# Shift source positions", readLines(main)), main)
  shifted <- run_audit(plan_audit(root), tempfile("astr-repeat-shifted-"), hash_outputs = TRUE)
  runtime_keys <- function(audit) {
    evaluations <- Filter(function(item) length(item$run_ids) > 0L, audit$evaluations)
    vapply(evaluations, `[[`, "", "key")
  }
  expect_identical(runtime_keys(shifted), runtime_keys(results[[1L]]))
})
