test_that("a focused report includes collateral writers and live changes", {
  root <- project(list("make.R" = 'saveRDS(1,"x")',
                       "archive/old.R" = 'saveRDS(2,"./x")',
                       "report.R" = c('readRDS("x")', 'saveRDS(x, "y")'),
                       "consume.R" = 'readRDS("y")',
                       "unrelated.R" = 'saveRDS(2,"z")'))
  index_audit(root)
  context <- focus_audit("script:report.R", root)
  expect_identical(context$status, "resolved")
  expect_setequal(unlist(context$upstream), c("make.R", "archive/old.R"))
  expect_identical(context$downstream, list("consume.R"))
  expect_identical(context$coverage$target_code_executed, FALSE)
  expect_true("multiple_writer_candidates" %in% vapply(context$warnings, function(x) x$code, ""))
  path <- focus_audit("x", root)
  expect_identical(path$writer$determination, "holds")
  expect_length(path$writers, 2L)
  expect_identical(path, focus_audit("x", root))
  limited <- focus_audit("x", root, limit = 1L)
  expect_length(limited$writers, 1L)
  expect_equal(limited$totals$writers, 2L)
  expect_true(limited$truncated)
  writeLines('saveRDS(2, "moved")', file.path(root, "archive/old.R"))
  expect_length(focus_audit("x", root)$writers, 1L)
  expect_identical(focus_audit("path:future", root)$writer$determination, "not_holds")
  expect_identical(focus_audit("report.R", root)$status, "ambiguous")
})

test_that("an inventory match and a missing writer are distinct from verified absence", {
  root <- project(list("dynamic.R" = 'saveRDS(1, file.path(folder,"out"))', "out" = "present"))
  index_audit(root)
  report <- focus_audit("out", root)
  expect_identical(report$status, "resolved")
  expect_identical(report$writer$determination, "undetermined")
  expect_true(length(report$writer$blocking) > 0L)
  expect_identical(report$writer$resolves_with$input, "value")
  expect_equal(report$coverage$unresolved_io, 1L)
  expect_true("folder" %in% unlist(focus_audit("script:dynamic.R", root)$unresolved[[1]]$symbols))
  expect_identical(focus_audit("no-such-function", root)$status, "not_found")
})

test_that("focused functions retain call sites, sourced links and structure peers", {
  root <- project(list(
    "helper.R" = 'load_data <- function(path) readRDS(path)',
    "main.R" = c('source("helper.R")', 'load_data("x")'),
    "another.R" = 'alternative <- function(path) readRDS(path)'
  ))
  index_audit(root)
  result <- focus_audit("load_data", root)
  expect_identical(result$target$type, "function")
  expect_true("main.R" %in% unlist(result$downstream))
  expect_true(length(result$duplicates) > 0L)
  expect_true("helper.R" %in% unlist(focus_audit("script:main.R", root)$upstream))
})

test_that("compact commands bound output and do not suppress a nonzero status", {
  root <- project(list("a.R" = 'saveRDS(x,"a")', "b.R" = 'saveRDS(x,"b")'))
  index_audit(root)
  writeLines('saveRDS(x,"a")', file.path(root,"b.R"))
  result <- capture.output(status <- astr_cli(c("context","a","--root",root,"--format","compact")))
  expect_identical(status, 0L)
  expect_identical(jsonlite::fromJSON(paste(result, collapse = "\n"))$type, "audit_focus")
  checked <- capture.output(status <- astr_cli(c("check",root,"--changed","--format","compact")))
  expect_identical(status, 1L)
  data <- jsonlite::fromJSON(paste(checked, collapse = "\n"), simplifyVector = FALSE)
  expect_identical(data$warnings[[1L]]$code, "multiple_writer_candidates")
  expect_identical(data$totals$blocking, 1L)
  expect_error(focus_audit("a", root, limit = 0L), "limit")
})
