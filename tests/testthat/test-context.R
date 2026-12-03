test_that("context resolves explicit targets and keeps graph and policy evidence", {
  root <- project(list(
    "make.R" = 'saveRDS(1, "data.rds")',
    "other.R" = 'saveRDS(2, "data.rds")',
    "report.R" = c('x <- readRDS("data.rds")', 'readRDS(unresolved)', 'saveRDS(x, "report.rds")'),
    "use.R" = 'readRDS("report.rds")',
    "notes.txt" = "unreferenced"
  ))
  audit <- audit_project(root)
  by_script <- context_audit("report.R", audit)
  expect_identical(by_script$status, "ambiguous")
  expect_setequal(vapply(by_script$candidates, `[[`, "", "type"), c("script", "path"))
  context <- context_audit("script:report.R", audit)
  expect_identical(context$status, "resolved")
  expect_true("make.R" %in% vapply(context$upstream$nodes, `[[`, "", "key"))
  expect_true("use.R" %in% vapply(context$downstream$nodes, `[[`, "", "key"))
  expect_true("reads_file" %in% vapply(context$upstream$edges, `[[`, "", "type"))
  expect_length(context$unresolved, 1L)
  expect_true("/owners" %in% vapply(context$required_inputs, `[[`, "", "pointer"))
  expect_true("value" %in% vapply(context$required_inputs, `[[`, "", "input"))
  expect_true("multiple_writer_candidates" %in% vapply(context$findings, `[[`, "", "code"))
  writer <- context_audit("script:make.R", audit)
  expect_identical(vapply(writer$other_writers$candidates, `[[`, "", "script"), "other.R")
  file <- context_audit("data.rds", audit)
  expect_equal(length(file$other_writers$candidates), 2L)
  expect_identical(context_audit("notes.txt", audit)$target$type, "path")
  expect_identical(context_audit("unknown", audit)$status, "not_found")
})

test_that("context uses stable function keys and carries current equivalence evidence", {
  root <- project(list(
    "a.R" = c('readRDS("unrelated.rds")', 'fit <- function(x) { readRDS(x); x }'),
    "b.R" = 'fit <- function(y) { readRDS(y); y }'
  ))
  audit <- audit_project(root, equivalence_levels = c("L1", "L2"))
  ambiguous <- context_audit("fit", audit)
  expect_length(ambiguous$candidates, 2L)
  first <- ambiguous$candidates[[1L]]
  selector <- paste0(first$type, ":", first$key)
  context <- context_audit(selector, audit)
  expect_identical(context$status, "resolved")
  expect_setequal(vapply(context$equivalence, `[[`, "", "level"), c("L1", "L2"))
  expect_length(context$io, 1L)
  expect_length(context$unresolved, 1L)
  expect_identical(context_audit(selector, audit), context)
  discover <- scan_project
  local_mocked_bindings(scan_project = function(...) {
    result <- discover(...)
    result$scripts <- rev(result$scripts)
    result
  }, .package = "astr")
  expect_identical(context_audit(selector, audit_project(root, equivalence_levels = c("L1", "L2"))), context)
  path <- file.path(root, context$target$record$script)
  writeLines(c("# moved", readLines(path)), path)
  shifted <- context_audit(selector, audit_project(root, equivalence_levels = c("L1", "L2")))
  expect_identical(shifted$target$key, context$target$key)
  expect_identical(vapply(shifted$equivalence, `[[`, "", "key"),
                   vapply(context$equivalence, `[[`, "", "key"))
})

test_that("context CLI reuses saved data and brief renders every JSON fact unchanged", {
  root <- project(list("main.R" = 'readRDS("data.rds")'))
  file <- tempfile(fileext = ".json")
  write_audit(audit_project(root), file)
  unlink(root, recursive = TRUE)
  json <- capture.output(status <- astr_cli(c("context", "data.rds", "--audit", file)))
  expect_identical(status, 0L)
  facts <- jsonlite::fromJSON(paste(json, collapse = "\n"), simplifyVector = FALSE)
  brief <- capture.output(status <- astr_cli(c("context", "data.rds", "--audit", file, "--format", "brief")))
  expect_identical(status, 0L)
  expect_identical(brief[[1L]], "# Audit context")
  starts <- which(brief == "```json")
  ends <- which(brief == "```")
  blocks <- Map(function(start, end) {
    jsonlite::fromJSON(paste(brief[seq.int(start + 1L, end - 1L)], collapse = "\n"),
                       simplifyVector = FALSE)
  }, starts, ends)
  expect_identical(blocks, unname(facts))
  missing <- capture.output(status <- astr_cli(c("context", "missing", "--audit", file)))
  expect_identical(status, 2L)
  expect_identical(jsonlite::fromJSON(paste(missing, collapse = "\n"))$status, "not_found")
})
