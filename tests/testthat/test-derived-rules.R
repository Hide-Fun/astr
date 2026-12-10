derived_events <- function(audit) Filter(function(x) !is.null(x$derived_rule), audit$io)

test_that("a wrapper call derives a write with stable origin and impact", {
  root <- project(list(
    "main.R" = c('save_result <- function(x, path) saveRDS(x, path)',
      'save_result(x, "out.rds")'),
    "reader.R" = 'readRDS("out.rds")'
  ))
  audit <- audit_project(root)
  expect_length(audit$derived_rules, 1L)
  rule <- audit$derived_rules[[1L]]
  write <- derived_events(audit)[[1L]]
  expect_identical(rule$origin, audit$io[[1L]]$key)
  expect_identical(write$derived_rule, rule$key)
  expect_identical(write$path$anchored_path, file.path(audit$root, "out.rds"))
  expect_true(any(vapply(audit$graph$dependencies, function(x) {
    x$input_status == "producer_candidates"
  }, logical(1))))
  source <- file.path(root, "main.R")
  writeLines(c("# shift", readLines(source)), source)
  shifted <- audit_project(root)
  expect_identical(shifted$derived_rules, audit$derived_rules)
  expect_identical(derived_events(shifted)[[1L]]$key, write$key)
})

test_that("wrappers propagate IR through local aliases and a visible sourced function", {
  root <- project(list(
    "helpers.R" = c(
      'inner <- function(x, path) { actual <- path; if (flag) saveRDS(x, actual) }',
      'outer <- function(x, name = "result.rds") inner(x, file.path("outputs", name))'
    ),
    "main.R" = c('source("helpers.R")', 'outer(x)')
  ))
  audit <- audit_project(root)
  expect_length(audit$derived_rules, 2L)
  derived <- derived_events(audit)[[1L]]
  expect_identical(derived$script, "main.R")
  expect_identical(derived$path$anchored_path, file.path(audit$root, "outputs/result.rds"))
  expect_true(all(vapply(audit$derived_rules, `[[`, "", "reachability") == "conditional"))
  warm <- audit_project(root, cache = file.path(root, ".astr", "cache"))
  expect_identical(warm$derived_rules, audit$derived_rules)
  expect_identical(derived_events(warm), derived_events(audit))
})

test_that("unresolved wrapper effects do not produce a resolved path", {
  root <- project(list("main.R" = c(
    'wrap <- function(x,p) { mutate_environment(); saveRDS(x,p) }',
    'wrap(x, "not-guaranteed.rds")'
  )))
  expect_length(derived_events(audit_project(root)), 0L)
})
