intent_result <- function(check, rule) {
  results <- Filter(function(x) x$code == rule, check$intent$evaluations)
  expect_length(results, 1L)
  results[[1L]]$determination
}

test_that("task intent sees new reads, writes and lost producers even when old outputs still exist", {
  root <- project(list("make.R" = 'saveRDS(1, "old")', "use.R" = 'readRDS("old")',
                       "old" = "existing", "raw" = "data", "other.R" = 'saveRDS(2,"new")'))
  index_audit(root)
  intent <- list(
    scripts = list("make.R"), expected_outputs = list("new"),
    allow_new_outputs = FALSE, allow_new_inputs = FALSE, allow_new_writers = FALSE,
    allow_removed_outputs = FALSE, allow_broken_dependencies = FALSE
  )
  writeLines(c('readRDS("raw")','saveRDS(1, "new")', 'saveRDS(2,"unexpected")'), file.path(root, "make.R"))
  result <- check_audit(root, intent = intent)
  expect_identical(result$exit_code, 1L)
  for (rule in c("new_output", "new_input", "new_writer", "removed_output", "broken_dependency")) {
    expect_identical(intent_result(result, rule), "holds")
  }
  expect_identical(intent_result(result, "missing_expected_output"), "not_holds")
  expect_identical(result$intent, check_audit(root, intent = intent, full = TRUE)$intent)
  expect_identical(check_audit(root, intent = intent, fail_on = "none")$exit_code, 0L)
})

test_that("an allowed output and input do not authorize other scripts or duplicate implementations", {
  root <- project(list("a.R" = 'f <- function(x) x + 1', "b.R" = 'x <- 1', "raw" = "input"))
  index_audit(root)
  intent <- list(scripts = list("b.R"), expected_outputs = list("out"), expected_inputs = list("raw"),
                 allow_new_outputs = FALSE, allow_new_inputs = FALSE, allow_new_duplicates = FALSE)
  writeLines(c('x <- readRDS("raw")', 'saveRDS(x, "out")'), file.path(root, "b.R"))
  ok <- check_audit(root, intent = intent)
  expect_identical(ok$exit_code, 0L)
  expect_identical(intent_result(ok, "new_input"), "not_holds")
  expect_identical(intent_result(ok, "new_output"), "not_holds")
  writeLines('g <- function(x) x + 1', file.path(root, "external.R"))
  bad <- check_audit(root, intent = intent)
  expect_identical(bad$exit_code, 1L)
  expect_identical(intent_result(bad, "unexpected_script"), "holds")
  expect_identical(intent_result(bad, "new_duplicate"), "holds")
})

test_that("a transfer is a side effect without being a proven producer", {
  root <- project(list("a.R" = 'x <- 1'))
  index_audit(root)
  writeLines(c('file.copy("from","backup")', 'file.rename("a","b")', 'unlink("c")', 'list.files("dir")'),
             file.path(root,"a.R"))
  intent <- list(scripts = list("a.R"), expected_outputs = list("backup"),
                 allow_new_deletes = FALSE, allow_new_searches = FALSE, allow_new_outputs = FALSE)
  check <- check_audit(root, intent = intent)
  expect_identical(intent_result(check, "new_delete"), "holds")
  expect_identical(intent_result(check, "new_search"), "holds")
  expect_identical(intent_result(check, "new_output"), "holds")
  expect_identical(intent_result(check, "missing_expected_output"), "undetermined")
  expect_error(check_audit(root, intent = list(scripts = list("../escape"))), "path")
  expect_error(check_audit(root, intent = list(scripts = list("a.R"), allow_all = TRUE)), "fields")
  expect_error(check_audit(root, intent = list(scripts = list("a.R"), allow_new_outputs = "false")), "logical")
})

test_that("an unresolved task is reported without stopping the agent by default", {
  root <- project(list("plot.R" = 'saveRDS(1,"figure")'))
  index_audit(root)
  writeLines('saveRDS(1, destination)', file.path(root, "plot.R"))
  intent <- list(scripts = list("plot.R"), expected_outputs = list("figure"), allow_new_outputs = FALSE)
  report <- check_audit(root, intent = intent)
  expect_identical(report$exit_code, 0L)
  expect_false(report$intent$blocked)
  expect_identical(intent_result(report, "missing_expected_output"), "undetermined")
  expect_identical(intent_result(report, "new_output"), "undetermined")
  expect_identical(report$intent$on_undetermined, "report")
  expect_gt(report$intent$undetermined, 0L)
  expect_length(report$intent$changes$new_unresolved, 1L)
  loose <- check_audit(root, intent = list(scripts = list("plot.R")))
  expect_identical(intent_result(loose, "output_unresolved"), "undetermined")
  expect_identical(loose$exit_code, 0L)
  intent_file <- file.path(root, ".astr", "task.json")
  write_json_document(intent, intent_file)
  out <- capture.output(status <- astr_cli(c("check", root, "--intent", intent_file, "--format", "compact")))
  expect_identical(status, 0L)
  compact <- jsonlite::fromJSON(paste(out, collapse = "\n"), simplifyVector = FALSE)
  expect_identical(compact$totals$undetermined, 2L)
  expect_identical(compact$intent[[1L]]$blocking[[1L]]$reason, "expected_writer_unresolved")
  expect_false(compact$intent_blocked)
  intent$on_undetermined <- "block"
  expect_identical(check_audit(root, intent = intent)$exit_code, 1L)
  intent$on_undetermined <- "report"
  writeLines(c('saveRDS(1, destination)', 'saveRDS(2, "surprise")'), file.path(root, "plot.R"))
  mixed <- check_audit(root, intent = intent)
  expect_identical(mixed$exit_code, 1L)
  expect_true(mixed$intent$blocked)
  expect_identical(intent_result(mixed, "new_output"), "holds")
})

test_that("unresolved replacements cannot prove that an existing handoff disappeared", {
  root <- project(list("make.R" = 'saveRDS(1, "out")', "consume.R" = 'readRDS("out")',
                       "out" = "previous artifact"))
  index_audit(root)
  intent <- list(scripts = list("make.R"), expected_outputs = list("out"),
                 allow_removed_outputs = FALSE, allow_broken_dependencies = FALSE,
                 allow_new_deletes = FALSE)
  for (replacement in c('saveRDS(1, destination)', 'unknown_writer()', 'file.copy("x", "out")')) {
    writeLines(replacement, file.path(root, "make.R"))
    result <- check_audit(root, intent = intent)
    expect_identical(result$intent, check_audit(root, intent = intent, full = TRUE)$intent)
    expect_length(result$intent$changes$removed_output, 1L)
    expect_length(result$intent$changes$broken_dependency, 1L)
    expect_identical(intent_result(result, "removed_output"), "undetermined")
    expect_identical(intent_result(result, "broken_dependency"), "undetermined")
    expect_identical(result$exit_code, 0L)
  }
  writeLines(c('unlink("out")', 'saveRDS(1, destination)'), file.path(root, "make.R"))
  result <- check_audit(root, intent = intent)
  expect_identical(intent_result(result, "new_delete"), "holds")
  expect_identical(intent_result(result, "removed_output"), "undetermined")
  expect_identical(result$exit_code, 1L)
})

test_that("an unavailable declared script stays visible even in a compact check", {
  root <- project(list("make.R" = "x <- 1"))
  index_audit(root)
  for (name in c("absent.R", "make.R")) {
    if (name == "make.R") writeLines("x <-", file.path(root, name))
    result <- check_audit(root, intent = list(scripts = list(name)), compact = TRUE)
    expect_identical(result$intent[[1L]]$code, "script_unavailable")
    expect_identical(result$intent[[1L]]$determination, "undetermined")
    expect_identical(result$exit_code, 0L)
  }
})

test_that("searches and ordinary reads are distinct even when unresolved", {
  root <- project(list("main.R" = "x <- 1"))
  index_audit(root)
  intent <- list(scripts = list("main.R"), allow_new_inputs = FALSE, allow_new_searches = FALSE)
  writeLines("list.files(folder)", file.path(root, "main.R"))
  result <- check_audit(root, intent = intent)
  expect_identical(intent_result(result, "new_input"), "not_holds")
  expect_identical(intent_result(result, "new_search"), "undetermined")
  writeLines("readRDS(file)", file.path(root, "main.R"))
  result <- check_audit(root, intent = intent)
  expect_identical(intent_result(result, "new_input"), "undetermined")
  expect_identical(intent_result(result, "new_search"), "not_holds")
})
