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

symbol_determinations <- function(audit, code) {
  vapply(Filter(function(x) x$code == code, audit$evaluations), `[[`, "", "determination")
}

test_that("same-name definitions and assignments have three explicit outcomes", {
  root <- project(list(
    "first.R" = c('f <- function() 1', 'shared <- 1'),
    "second.R" = c('f <- function() 2', 'shared <- 2'),
    "main.R" = '# separate scripts'
  ))
  main <- file.path(root, "main.R")
  codes <- c("duplicate_definition", "shadowed_by_source", "global_multiple_assignment")
  separate <- audit_project(root)
  for (code in codes) expect_true(all(symbol_determinations(separate, code) == "not_holds"))
  expect_identical(symbol_determinations(separate, "same_name_definitions"), "holds")
  expect_true(all(symbol_determinations(separate, "unreferenced_definition") == "holds"))

  writeLines(c('source("first.R")', 'source("second.R")', 'f()'), main)
  joined <- audit_project(root)
  for (code in codes) {
    expect_true(length(symbol_determinations(joined, code)) > 0L)
    expect_true(all(symbol_determinations(joined, code) == "holds"))
  }
  expect_identical(symbol_determinations(joined, "same_name_definitions"), "not_holds")
  expect_setequal(symbol_determinations(joined, "unreferenced_definition"), c("holds", "not_holds"))
  replacement <- Filter(function(x) x$code == "shadowed_by_source", joined$findings)[[1L]]
  expect_length(replacement$definition_keys, 2L)

  writeLines(c('source("first.R")', 'if (flag) source("second.R")', 'do.call(unknown, list())'), main)
  conditional <- audit_project(root)
  for (code in c(codes, "same_name_definitions", "unreferenced_definition")) {
    outcomes <- symbol_determinations(conditional, code)
    expect_true(length(outcomes) > 0L && all(outcomes == "undetermined"), info = code)
  }
  blockers <- Filter(function(x) x$determination == "undetermined", conditional$evaluations)
  expect_true(all(vapply(blockers, function(x) {
    length(x$blocking) > 0L && !is.null(x$resolves_with$pointer)
  }, logical(1))))
})

test_that("unresolved environment changes break an otherwise known source overwrite", {
  root <- project(list(
    "a.R" = 'f <- function() 1',
    "b.R" = 'f <- function() 2',
    "main.R" = c('source("a.R")', 'eval(change)', 'source("b.R")', 'f()')
  ))
  result <- audit_project(root)
  expect_identical(symbol_determinations(result, "shadowed_by_source"), "undetermined")
  expect_true("not_holds" %in% symbol_determinations(result, "unreferenced_definition"))
  expect_true("undetermined" %in% symbol_determinations(result, "unreferenced_definition"))
})

test_that("baseline suppression is held when repeated definitions cannot be matched", {
  root <- project(list("duplicate.R" = rep('f <- function() 1', 2L)))
  before <- audit_project(root)
  baseline <- baseline_audit(root)
  expect_identical(check_audit(root, baseline)$exit_code, 0L)
  writeLines(c('f <- function() 1', 'f <- function() 2'), file.path(root, "duplicate.R"))
  after <- audit_project(root)
  diff <- diff_audits(before, after)
  expect_true(any(vapply(diff$changes$finding, `[[`, "", "classification") == "unmatched"))
  check <- check_audit(root, baseline)
  warning <- Filter(function(x) x$code == "duplicate_definition", check$warnings)[[1L]]
  expect_identical(warning$transition, "unmatched")
  expect_identical(check$exit_code, 1L)
})
