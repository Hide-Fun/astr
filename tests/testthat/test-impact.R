impact_version <- function(result, version = "head") {
  Filter(function(x) x$version == version, result$versions)[[1L]]
}

test_that("impact follows multiple file handoffs and reports unresolved boundaries", {
  root <- project(list(
    "prepare.R" = 'saveRDS(x, "first.rds")',
    "fit.R" = c('readRDS("first.rds")', 'saveRDS(x, "second.rds")'),
    "report.R" = c('readRDS("second.rds")', 'saveRDS(x, unknown_path)')
  ))
  audit <- audit_project(root)
  result <- impact_audit(audit, "prepare.R:1", depth = 20L)
  expect_identical(impact_audit(audit, "prepare.R:1"), result)
  downstream <- impact_version(result)$downstream
  script <- Filter(function(x) x$type == "script" && x$key == "report.R", downstream)[[1L]]
  expect_identical(vapply(script$via, `[[`, "", "type"), c(
    "writes_file", "reads_file", "script_reads", "script_writes",
    "writes_file", "reads_file", "script_reads"
  ))
  expect_identical(script$depth, 7L)
  expect_true(any(vapply(result$boundary, function(x) {
    x$blocking[[1L]]$kind == "unresolved_path"
  }, logical(1))))
  limited <- impact_version(impact_audit(audit, "prepare.R:1", depth = 1L))
  expect_true(all(vapply(limited$downstream, `[[`, 1L, "depth") <= 1L))
  upstream <- impact_version(impact_audit(audit, "report.R:1"))$upstream
  expect_true(any(vapply(upstream, function(x) x$type == "script" && x$key == "prepare.R", logical(1))))
})

test_that("unified diff uses base for deleted lines and both sides of explicit renames", {
  root <- project(list("old.R" = c('# keep', 'readRDS("old")')))
  base <- audit_project(root)
  file.rename(file.path(root, "old.R"), file.path(root, "new.R"))
  writeLines(c('# keep', 'readRDS("new")'), file.path(root, "new.R"))
  head <- audit_project(root)
  patch <- c(
    "diff --git a/old.R b/new.R", "rename from old.R", "rename to new.R",
    "--- a/old.R", "+++ b/new.R", "@@ -1,2 +1,2 @@", " # keep",
    '-readRDS("old")', '+readRDS("new")'
  )
  actual <- impact_audit(head, diff = patch, base_audit = base, depth = 0L)
  expect_identical(vapply(actual$versions, `[[`, "", "version"), c("base", "head"))
  expect_true(any(vapply(impact_version(actual, "base")$downstream, function(x) {
    x$type == "io" && x$key == base$io[[1L]]$key
  }, logical(1))))
  expect_true(any(vapply(impact_version(actual)$downstream, function(x) {
    x$type == "io" && x$key == head$io[[1L]]$key
  }, logical(1))))
  no_base <- impact_audit(head, diff = patch)
  expect_true(all(vapply(no_base$boundary, function(x) {
    x$blocking[[1L]]$reason == "base_audit_required"
  }, logical(1))))
  expect_error(impact_audit(head, diff = head(patch, -1L)), "inside a hunk")
})

test_that("impact follows source references and uses a stable choice among tied paths", {
  root <- project(list(
    "config.R" = 'x <- 1',
    "main.R" = 'source("config.R")',
    "reader.R" = c('readRDS("one")', 'readRDS("two")')
  ))
  writeLines(c(
    'source("config.R")',
    sprintf('saveRDS(x, "%s")', file.path(normalizePath(root), c("one", "two")))
  ), file.path(root, "main.R"))
  audit <- audit_project(root)
  result <- impact_audit(audit, "config.R:1")
  reader <- function(result) Filter(function(x) {
    x$type == "script" && x$key == "reader.R"
  }, impact_version(result)$downstream)[[1L]]
  expect_identical(reader(result)$via[[1L]]$type, "sources_script")
  shuffled <- audit
  shuffled$graph$accesses <- rev(shuffled$graph$accesses)
  expect_identical(reader(result), reader(impact_audit(shuffled, "config.R:1")))
})

test_that("saved impact and context reuse the traversal index from the audit join", {
  root <- project(list(
    "make.R" = c('f <- function(x) saveRDS(x, "out.rds")', 'saveRDS(1, "out.rds")', 'f(1)'),
    "read.R" = 'readRDS("out.rds")'
  ))
  audit <- audit_project(root)
  expect_true(length(audit$traversal$edges) > 0L)
  expect_identical(audit$traversal, audit_project(root)$traversal)
  legacy <- audit
  legacy$traversal <- NULL
  impact <- impact_audit(legacy, ranges = "make.R:2")
  context <- context_audit("f", legacy)
  saved <- tempfile(fileext = ".json")
  write_audit(audit, saved)
  local_mocked_bindings(build_traversal_index = function(...) {
    stop("saved audit must not rebuild its traversal index")
  }, .package = "astr")
  expect_identical(impact_audit(saved, ranges = "make.R:2"), impact)
  expect_equal(context_audit("f", saved)$upstream, context$upstream)
  expect_equal(context_audit("f", saved)$downstream, context$downstream)
})
