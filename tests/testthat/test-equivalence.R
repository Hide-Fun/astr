test_that("equivalence keeps token structure, normalizes locals and preserves literal kinds", {
  root <- project(list("main.R" = c(
    'f <- function(a) { b <- a + 1L; b }',
    'g <- function(a){ b <- a + 1L; b } # same tokens',
    'h <- function(x) { y <- x + 1L; y }',
    'i <- function(x) { y <- x + 3L; y }',
    'j <- function(x) { y <- x + 3; y }',
    'k <- function(x) { y <- x + NA_integer_; y }',
    'l <- function(x) { y <- x + NA_real_; y }',
    'm <- function(a) { b <- a + 1L; external }',
    'n <- function(a) { b <- a + 1L; a }'
  )))
  audit <- audit_project(root, equivalence_levels = c("L0", "L1", "L2"))
  expect_false(any(vapply(audit$findings, function(x) x$code == "forbidden_equivalence", FALSE)))
  classes <- Filter(function(x) x$kind == "function", audit$equivalence$classes)
  expect_equal(vapply(classes, `[[`, "", "level"), c("L0", "L1", "L2"))
  expect_equal(lapply(classes, function(group) {
    vapply(group$members, `[[`, "", "name")
  }), list(c("f", "g"), c("f", "g", "h"), c("f", "g", "h", "i")))
})

test_that("lexical correspondence handles right assignment, loops and uncertain bindings", {
  root <- project(list("main.R" = c(
    'f <- function(x) { for (a in x) { a -> b; print(b) } }',
    'g <- function(y) { for (c in y) { c -> d; print(d) } }',
    'h <- function(x) { if (x) a <- 1; a }',
    'i <- function(y) { if (y) b <- 2; b }',
    'j <- function(x) { x <- 1; get("x") }',
    'k <- function(y) { y <- 1; get("y") }'
  )))
  audit <- audit_project(root, equivalence_levels = c("L0", "L1", "L2"))
  groups <- Filter(function(x) x$kind == "function", audit$equivalence$classes)
  expect_equal(vapply(groups, `[[`, "", "level"), c("L1", "L2"))
  expect_true(all(vapply(groups, function(x) {
    identical(vapply(x$members, `[[`, "", "name"), c("f", "g"))
  }, FALSE)))
  excluded <- Filter(function(x) x$member$kind == "function", audit$equivalence$excluded)
  expect_equal(vapply(excluded, `[[`, "", "reason"), rep(
    c("binding_reference_unresolved", "dynamic_binding_syntax"), each = 2L
  ))
})

test_that("block thresholds and forbidden levels apply through scan", {
  root <- project(list(
    "main.R" = c('f <- function(x) x + 1L', 'g <- function(y) y + 2L', 'print(1)', 'print(2)'),
    ".astr/policy.json" = '{"forbid_equivalence":["L2"]}'
  ))
  ordinary <- audit_project(root)
  expect_false(any(vapply(ordinary$equivalence$classes, function(group) group$kind == "block", FALSE)))
  destination <- tempfile(fileext = ".json")
  expect_equal(astr_cli(c("scan", root, "--min-block-tokens", "4", "--output", destination)), 0L)
  audit <- read_saved_audit(destination)
  expect_equal(audit$inputs$parameters$min_block_tokens, 4L)
  forbidden <- Filter(function(x) x$code == "forbidden_equivalence", audit$findings)
  expect_length(forbidden, 2L)
  expect_true(all(vapply(forbidden, function(x) x$determination == "holds", FALSE)))
  expect_error(audit_project(root, min_block_tokens = 0), "positive integer")
})

test_that("nested functions resolve enclosing formals by lexical position", {
  root <- project(list("main.R" = c(
    'f <- function(x) { inner <- function(y) x + y; inner }',
    'g <- function(a) { outer <- function(b) a + b; outer }',
    'h <- function(a) { rm(a); function(b) a + b }'
  )))
  audit <- audit_project(root, equivalence_levels = c("L0", "L1", "L2"))
  classes <- Filter(function(x) x$kind == "function" && x$level == "L1", audit$equivalence$classes)
  expect_setequal(lapply(classes, function(group) vapply(group$members, `[[`, "", "name")),
                  list(c("f", "g"), c("inner", "outer")))
  reasons <- vapply(audit$equivalence$excluded, `[[`, "", "reason")
  expect_true("enclosing_environment_unresolved" %in% reasons)
})

test_that("equivalence keys survive input discovery order and shifted source lines", {
  root <- project(list(
    "a.R" = c('f <- function(x) x + 1L', '{ print(1L); print(2L) }'),
    "b.R" = c('g <- function(y) y + 2L', '{ print(3L); print(4L) }')
  ))
  first <- audit_project(root, equivalence_levels = c("L0", "L1", "L2"))$equivalence
  expect_identical(audit_project(root, equivalence_levels = c("L0", "L1", "L2"))$equivalence, first)
  discover <- scan_project
  local_mocked_bindings(scan_project = function(...) {
    result <- discover(...)
    result$scripts <- rev(result$scripts)
    result
  }, .package = "astr")
  expect_identical(audit_project(root, equivalence_levels = c("L0", "L1", "L2"))$equivalence, first)
  path <- file.path(root, "a.R")
  writeLines(c("# shifted source", readLines(path)), path)
  shifted <- audit_project(root, equivalence_levels = c("L0", "L1", "L2"))$equivalence
  expect_identical(vapply(shifted$classes, `[[`, "", "key"),
                   vapply(first$classes, `[[`, "", "key"))
})

test_that("structural comparisons run only for the requested and policy levels", {
  root <- project(list("a.R" = c('f <- function(x) x + 1L', 'g <- function(y) y + 2L')))
  compare <- equivalence_tokens
  seen <- list()
  local_mocked_bindings(equivalence_tokens = function(tree, definitions, levels) {
    seen[[length(seen) + 1L]] <<- levels
    compare(tree, definitions, levels)
  }, .package = "astr")
  ordinary <- audit_project(root)
  expect_length(seen, 0L)
  expect_identical(ordinary$inputs$parameters$equivalence_levels, list())
  first <- audit_project(root, equivalence_levels = "L2")
  expect_identical(seen, list("L2"))
  expect_identical(vapply(first$equivalence$classes, `[[`, "", "level"), "L2")
  dir.create(file.path(root, ".astr"))
  writeLines('{"forbid_equivalence":["L2"]}', file.path(root, ".astr", "policy.json"))
  second <- audit_project(root, equivalence_levels = "L0")
  expect_identical(seen[[2L]], c("L0", "L2"))
  expect_identical(second$inputs$parameters$equivalence_levels, list("L0", "L2"))
  expect_true(any(vapply(second$findings, function(x) x$code == "forbidden_equivalence", FALSE)))
  expect_error(audit_project(root, equivalence_levels = "L3"), "equivalence_levels")
})
