write_project_rules <- function(root, name, operation = "write", argument = "path", package = "project") {
  rule <- list(
    package = package, name = name, argument = argument, operation = operation,
    resource = "data", formals = list("x", "path"), template = FALSE, literal_input = FALSE,
    runtime_target = NULL, runtime_effect = NULL
  )
  key <- paste(package, name, sep = "::")
  write_json_document(stats::setNames(list(rule), key), file.path(root, ".astr", "rules.json"))
}

test_that("explicit package rules extend static IO and invalidate old baselines", {
  root <- project(list("main.R" = 'examplePkg::store(1, "out.rds")'))
  baseline <- baseline_audit(root)
  write_project_rules(root, "store", package = "examplePkg")
  audit <- audit_project(root)
  expect_length(audit$io, 1L)
  expect_identical(audit$io[[1L]]$rule, "examplePkg::store")
  expect_identical(audit$io[[1L]]$path$anchored_path, file.path(audit$root, "out.rds"))
  checked <- check_audit(root, baseline)
  expect_identical(checked$exit_code, 2L)
  expect_identical(checked$reasons[[1L]]$field, "rules_hash")

  write_project_rules(root, "store", argument = "absent", package = "examplePkg")
  expect_error(audit_project(root), "Invalid signature")
})

test_that("explicit and derived rules share provenance only when their IO agrees", {
  root <- project(list("main.R" = c(
    'wrapper <- function(x, path) saveRDS(x, path)',
    'wrapper("wrong.rds", "out.rds")'
  )))
  write_project_rules(root, "wrapper")
  cache <- file.path(root, ".astr", "cache")
  merged <- audit_project(root, cache = cache)
  expect_length(merged$io, 2L)
  key <- merged$derived_rules[[1L]]$key
  output <- merged$io[[2L]]
  expect_identical(output$rule_evidence, list(explicit = "project::wrapper", derived = list(key)))
  expect_identical(output$derived_rule, key)
  expect_identical(output$path$anchored_path, file.path(merged$root, "out.rds"))
  write_project_rules(root, "wrapper", argument = "x")
  conflict <- audit_project(root, cache = cache)
  expect_identical(conflict$meta$nondeterministic$cache$scripts[[1L]]$status, "miss")
  blocked <- Filter(function(x) x$code == "rule_conflict", conflict$findings)[[1L]]
  expect_identical(blocked$rule_evidence, output$rule_evidence)
  expect_identical(blocked$determination, "undetermined")
  expect_identical(blocked$resolves_with, list(input = "rules", pointer = "/project::wrapper"))
  expect_length(conflict$io[[2L]]$path$candidates, 0L)
  expect_false(any(vapply(conflict$graph$accesses, `[[`, FALSE, "contributes")))
})
