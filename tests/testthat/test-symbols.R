test_that("symbol summaries index assign, values, dynamic lookups and local scope", {
  root <- project(list(
    "defs.R" = c(
      'assign("shared", function(x) x)',
      'outer <- function() { local_fn <- function(z) z; local_fn(1) }'
    ),
    "use.R" = c(
      'source("defs.R")', 'shared(1)', 'lapply(1, shared)',
      'do.call("shared", list(1))', 'get("shared")', 'match.fun(name)'
    )
  ))
  audit <- audit_project(root)
  shared <- Filter(function(x) identical(x$name, "shared"), audit$definitions)[[1L]]
  local <- Filter(function(x) identical(x$name, "local_fn"), audit$definitions)[[1L]]
  outer <- Filter(function(x) identical(x$name, "outer"), audit$definitions)[[1L]]
  expect_identical(local$scope, outer$key)
  references <- Filter(function(x) x$script == "use.R" && identical(x$name, "shared"), audit$symbols$references)
  expect_identical(vapply(references, `[[`, "", "kind"), c("call", "value", "call", "value"))
  expect_true(all(vapply(references, function(x) identical(x$definitions, list(shared$key)), logical(1))))
  local_refs <- Filter(function(x) identical(x$name, "local_fn"), audit$symbols$references)
  expect_identical(local_refs[[1L]]$definitions, list(local$key))
  expect_true(any(vapply(audit$symbols$references, function(x) x$kind == "unknown_reference", logical(1))))
  impact <- impact_audit(audit, "defs.R:1")
  expect_true(any(vapply(impact$versions[[1L]]$downstream, function(x) {
    x$type == "script" && x$key == "use.R" && length(x$via) == 1L &&
      x$via[[1L]]$type == "calls_definition"
  }, logical(1))))
})

test_that("source visibility uses call order and marks conditional and cyclic links", {
  root <- project(list(
    "a.R" = 'f <- function() 1',
    "b.R" = 'f <- function() 2',
    "main.R" = c('source("a.R")', 'f()', 'source("b.R")', 'f()',
      'if (flag) source("a.R")'),
    "cycle1.R" = 'source("cycle2.R")',
    "cycle2.R" = 'source("cycle1.R")'
  ))
  audit <- audit_project(root)
  refs <- Filter(function(x) x$script == "main.R" && identical(x$name, "f"), audit$symbols$references)
  definitions <- stats::setNames(
    vapply(audit$definitions, `[[`, "", "key"),
    vapply(audit$definitions, `[[`, "", "script")
  )
  expect_identical(lapply(refs, `[[`, "definitions"), lapply(unname(definitions), list))
  reasons <- vapply(audit$symbols$source_links, function(x) x$reason %or% "", "")
  expect_identical(sum(reasons == "source_cycle"), 2L)
  expect_identical(sum(reasons == "source_order_unresolved"), 1L)
  cache <- file.path(root, ".astr", "cache")
  audit_project(root, cache = cache)
  expect_identical(audit_project(root, cache = cache)$symbols, audit$symbols)
})
