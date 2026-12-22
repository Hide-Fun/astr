candidate_values <- function(record) {
  unique(vapply(record$path$candidates, `[[`, "", "value"))
}

test_that("assignments preserve order, aliases, and chained assignment values", {
  root <- project(list(
    "main.R" = c(
      'p <- "old.rds"',
      'alias <- p',
      'p <- "new.rds"',
      'readRDS(alias)',
      'readRDS(p)',
      'a <- b <- "chained.rds"',
      'readRDS(a)',
      '"right.rds" -> p',
      'readRDS(p)',
      'p = file.path("out", paste0("sample", ".rds"))',
      'saveRDS(model, p)'
    )
  ))
  result <- audit_project(root)
  expect_equal(
    lapply(result$io, candidate_values),
    list("old.rds", "new.rds", "chained.rds", "right.rds", "out/sample.rds")
  )
  expect_true(all(vapply(
    result$io,
    function(x) x$path$resolution == "resolved",
    logical(1)
  )))
  expect_length(result$diagnostics, 0L)
})

test_that("branch alternatives retain correlations and the unresolved alternative", {
  root <- project(list(
    "main.R" = c(
      'if (flag) { dir <- "A"; name <- "x" } else { dir <- "B"; name <- "y" }',
      'readRDS(file.path(dir, paste0(name, ".rds")))',
      'if (other) path <- "known.rds" else path <- unknown_value',
      'readRDS(path)'
    )
  ))
  result <- audit_project(root)
  expect_equal(candidate_values(result$io[[1]]), c("A/x.rds", "B/y.rds"))
  expect_equal(result$io[[1]]$path$resolution, "candidates")
  expect_true(all(vapply(
    result$io[[1]]$path$candidates,
    function(x) length(x$when) == 1L,
    logical(1)
  )))
  expect_equal(candidate_values(result$io[[2]]), "known.rds")
  expect_equal(result$io[[2]]$path$resolution, "partial")
  expect_true("unbound_symbol" %in% codes(result))
})

test_that("constant branches retain inactive IO without polluting the following state", {
  root <- project(list(
    "main.R" = c(
      'p <- "before"',
      'if (TRUE) p <- "selected" else { p <- "inactive"; readRDS(p) }',
      'readRDS(p)',
      'q <- if (FALSE) "wrong" else "right"',
      'readRDS(q)'
    )
  ))
  result <- audit_project(root)
  expect_equal(
    lapply(result$io, candidate_values),
    list("inactive", "selected", "right")
  )
  expect_equal(result$io[[1]]$path$candidates[[1]]$reachability, "inactive")
  expect_equal(result$io[[2]]$path$candidates[[1]]$reachability, "potential")
})

test_that("finite loops use R vector recycling and carry the final assignment forward", {
  root <- project(list(
    "main.R" = c(
      'for (p in file.path(c("A", "B"), c("one", "two"))) {',
      '  name <- paste0(p, ".rds")',
      '  saveRDS(x, name)',
      '}',
      'readRDS(name)',
      'for (i in 1:3) saveRDS(x, paste0("run", i, ".rds"))',
      'readRDS(c("not", "alternatives"))'
    )
  ))
  result <- audit_project(root)
  expect_equal(candidate_values(result$io[[1]]), c("A/one.rds", "B/two.rds"))
  expect_equal(candidate_values(result$io[[2]]), "B/two.rds")
  expect_equal(candidate_values(result$io[[3]]), paste0("run", 1:3, ".rds"))
  expect_length(result$io[[4]]$path$candidates, 0L)
  expect_equal(result$io[[4]]$path$reason, "non_scalar_path")
})

test_that("revisited syntax keeps each branch and loop value until the states really agree", {
  root <- project(list("main.R" = c(
    'if (flag) { folder <- "A"; stem <- "x" } else { stem <- "y"; folder <- "B" }',
    'for (ext in c("pdf", "png")) {',
    '  saveRDS(x, file.path(folder, paste0(stem, ".", ext)))',
    '}',
    'folder <- "common"',
    'stem <- "same"',
    'readRDS(file.path(folder, stem))'
  )))
  report <- audit_project(root)
  expect_identical(candidate_values(report$io[[1L]]), c("A/x.pdf", "A/x.png", "B/y.pdf", "B/y.png"))
  expect_length(report$io[[2L]]$path$candidates, 1L)
  expect_identical(candidate_values(report$io[[2L]]), "common/same")
  expect_length(report$diagnostics, 0L)
})

test_that("empty loops and unsupported loop control do not reuse stale values", {
  root <- project(list(
    "main.R" = c(
      'i <- "before"',
      'for (i in c()) readRDS(i)',
      'readRDS(i)',
      'p <- "old"',
      'for (j in 1:2) { p <- "new"; if (flag) break }',
      'readRDS(p)',
      'q <- "old"',
      'while (flag) q <- choose()',
      'readRDS(q)'
    )
  ))
  result <- audit_project(root)
  expect_equal(result$io[[1]]$path$unresolved[[1]]$reachability, "inactive")
  expect_length(result$io[[2]]$path$candidates, 0L)
  expect_length(result$io[[3]]$path$candidates, 0L)
  expect_length(result$io[[4]]$path$candidates, 0L)
  expect_true(all(
    c("loop_control_unresolved", "loop_unresolved") %in% codes(result)
  ))
})

test_that("unknown calls, assignments, and source effects invalidate previous bindings", {
  root <- project(list(
    "main.R" = c(
      'p <- "stale"',
      'p <- choose()',
      'readRDS(p)',
      'p <- "stale"',
      'mutate_environment()',
      'readRDS(p)',
      'p <- "stale"',
      'p[1] <- "new"',
      'readRDS(p)',
      'p <- "stale"',
      'source("config")',
      'readRDS(p)'
    ),
    "config" = 'p <- "from-config"'
  ))
  result <- audit_project(root)
  data_io <- Filter(function(x) x$resource == "data", result$io)
  expect_true(all(vapply(
    data_io,
    function(x) length(x$path$candidates) == 0L,
    logical(1)
  )))
  expect_true(all(
    c(
      "unsupported_call",
      "assignment_unresolved",
      "environment_effects_unresolved"
    ) %in%
      codes(result)
  ))
})

test_that("unsupported effects inside operators cannot leave stale bindings", {
  root <- project(list(
    "main.R" = c('p <- "stale"', 'flag && {p <- "changed"; TRUE}', 'readRDS(p)')
  ))
  result <- audit_project(root)
  expect_length(result$io[[1]]$path$candidates, 0L)
  expect_true("unknown_call_effects" %in% codes(result))
})

test_that("pure helpers support defaults and lexical globals without running user code", {
  root <- project(list(
    "main.R" = c(
      'prefix <- "old"',
      'make_path <- function(id, ext = ".rds") { name <- paste0(id, ext); file.path(prefix, name) }',
      'prefix <- "data"',
      'outer <- function(id) { prefix <- "local"; make_path(id) }',
      'readRDS(outer("a"))',
      'readRDS(make_path(ext = ".csv", id = "b"))',
      'danger <- function() { writeLines("executed", "SENTINEL"); "x.rds" }',
      'readRDS(danger())'
    )
  ))
  result <- audit_project(root)
  outside <- Filter(function(x) !"function" %in% unlist(x$context), result$io)
  expect_equal(candidate_values(outside[[1]]), "data/a.rds")
  expect_equal(candidate_values(outside[[2]]), "data/b.csv")
  expect_length(outside[[3]]$path$candidates, 0L)
  expect_false(file.exists(file.path(root, "SENTINEL")))
})

test_that("definitions and quoted assignments cannot mutate outer path bindings", {
  root <- project(list(
    "main.R" = c(
      'p <- "outer"',
      'f <- function() {p <- "inner"; readRDS(p)}',
      'quote({p <- "quoted"; readRDS(p)})',
      'readRDS(p)'
    )
  ))
  result <- audit_project(root)
  expect_equal(
    lapply(result$io, candidate_values),
    list("inner", "quoted", "outer")
  )
  expect_equal(result$io[[1]]$path$candidates[[1]]$reachability, "deferred")
  expect_equal(result$io[[2]]$path$candidates[[1]]$reachability, "quoted")
  expect_equal(result$io[[3]]$path$resolution, "resolved")
})

test_that("expansion limits produce explicit incomplete results and terminate recursion", {
  root <- project(list(
    "main.R" = c(
      'for (i in 1:1000000000) readRDS(paste0(i, ".rds"))',
      'again <- function(x) again(x)',
      'readRDS(again("x"))'
    )
  ))
  result <- audit_project(root, max_expansions = 3L)
  expect_true("expansion_limit" %in% codes(result))
  expect_equal(result$configuration$max_expansions, 3L)
  expect_true(all(vapply(
    result$io,
    function(x) x$path$resolution == "unresolved",
    logical(1)
  )))
  branch <- project(list(
    "main.R" = c('if (flag) p <- "a" else p <- "b"', 'readRDS(p)')
  ))
  bounded <- audit_project(branch, max_expansions = 1L)
  expect_equal(bounded$io[[1]]$path$reason, "expansion_limit")
  expect_error(audit_project(root, max_expansions = 0L), "max_expansions")
  expect_error(audit_project(root, max_expansions = 1.5), "max_expansions")
  branching <- project(list(
    "main.R" = c(
      'grow <- function(n) if (n == 0) "x" else paste0(grow(n - 1), grow(n - 1))',
      'readRDS(grow(40))'
    )
  ))
  expect_true("expansion_limit" %in% codes(audit_project(branching)))
})

test_that("computed source references are discovered but never evaluated", {
  root <- project(list(
    "main.R" = c(
      'dir <- "scripts"',
      'p <- file.path(dir, "helper")',
      'source(p)'
    ),
    "scripts/helper" = 'writeLines("executed", "SENTINEL")'
  ))
  result <- audit_project(root)
  expect_equal(
    vapply(result$scripts, `[[`, "", "path"),
    c("main.R", "scripts/helper")
  )
  expect_false(file.exists(file.path(root, "SENTINEL")))
})

test_that("invalid path calculations stay unresolved without aborting the audit", {
  root <- project(list(
    "main.R" = c('readRDS(1 + "a")', 'readRDS("after.rds")')
  ))
  result <- audit_project(root)
  expect_equal(result$io[[1]]$path$reason, "invalid_path_expression")
  expect_length(result$io[[1]]$path$candidates, 0L)
  expect_equal(candidate_values(result$io[[2]]), "after.rds")
})

test_that("computed candidates and unresolved alternatives survive JSON serialization", {
  root <- project(list(
    "main.R" = c('if (flag) p <- "a" else p <- unknown', 'readRDS(p)')
  ))
  report <- audit_project(root)
  output <- tempfile(fileext = ".json")
  write_audit(report, output)
  parsed <- jsonlite::fromJSON(output, simplifyVector = FALSE)
  expect_equal(parsed$schema_version, "0.5.0")
  expect_equal(parsed$io[[1]]$path$resolution, "partial")
  expect_length(parsed$io[[1]]$path$candidates, 1L)
  expect_length(parsed$io[[1]]$path$unresolved, 1L)
  expect_equal(parsed$io[[1]]$path$candidates[[1]]$value, "a")
  expect_equal(audit_project(root), report)
})
