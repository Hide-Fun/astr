test_that("path constructors and formatting resolve in cached summaries", {
  root <- project(list("main.R" = c(
    'idx <- 4L',
    'readRDS(here::here("inputs", "item.rds"))',
    'saveRDS(x, fs::path("outputs/", sprintf("item-%03d", idx), ext = "rds"))',
    'readRDS(glue::glue("folder/file-{idx}-{{raw}}.rds"))',
    'readRDS(glue::glue("named-{run}.rds", run = "trial"))'
  )))
  namespaces <- intersect(c("here", "fs", "glue"), loadedNamespaces())
  audit <- audit_project(root)
  expected <- file.path(audit$root, c(
    "inputs/item.rds", "outputs/item-004.rds", "folder/file-4-{raw}.rds", "named-trial.rds"
  ))
  expect_identical(vapply(audit$io, function(x) x$path$anchored_path, ""), expected)
  expect_identical(intersect(c("here", "fs", "glue"), loadedNamespaces()), namespaces)
  cache <- file.path(root, ".astr", "cache")
  audit_project(root, cache = cache)
  expect_identical(audit_project(root, cache = cache)$io, audit$io)
})

test_that("interpolations and formatting outside the bounded syntax remain unresolved", {
  root <- project(list("main.R" = c(
    'readRDS(glue::glue("{system(\'printf bad\')}"))',
    'readRDS(sprintf("%1000000000s", "x"))',
    'readRDS(sprintf("%*s", 1000000L, "x"))',
    'readRDS(glue::glue("hello-{missing_binding}"))'
  )))
  audit <- audit_project(root)
  expect_true(all(vapply(audit$io, function(x) !length(x$path$candidates), logical(1))))
  expect_identical(vapply(audit$io, function(x) x$path$reason, ""), c(
    "unsupported_glue_template", "format_unresolved", "format_unresolved", "glue_binding_unresolved"
  ))
})

test_that("compiled cross-file values use the same path operators", {
  root <- project(list(
    "config.R" = 'iteration <- 7L',
    "main.R" = c('source("config.R")', 'readRDS(fs::path("run", sprintf("%02d", iteration), ext="rds"))')
  ))
  audit <- audit_project(root)
  read <- Filter(function(x) x$resource == "data", audit$io)[[1L]]
  expect_identical(read$path$anchored_path, file.path(audit$root, "run/07.rds"))
})

test_that("path components resolve in both local and sourced expressions", {
  root <- project(list(
    "config.R" = 'input <- "raw/a.csv.gz"',
    "main.R" = c(
      'readRDS(basename("raw/local.rds"))',
      'source("config.R")',
      'readRDS(file.path(dirname(input), paste0(tools::file_path_sans_ext(basename(input), compression = TRUE), ".rds")))'
    )
  ))
  audit <- audit_project(root)
  data <- Filter(function(io) io$resource == "data", audit$io)
  expect_identical(vapply(data, function(io) io$path$anchored_path, ""),
                   file.path(audit$root, c("local.rds", "raw/a.rds")))
})

test_that("existence checks keep both branches and preserve known paths", {
  root <- project(list("main.R" = c(
    'p <- "raw/data.rds"',
    'if (file.exists(p)) readRDS(p) else readRDS("fallback.rds")',
    'present <- base::dir.exists("raw")',
    'readRDS(p)'
  )))
  audit <- audit_project(root)
  expect_identical(vapply(audit$io, function(io) io$path$anchored_path, ""),
                   file.path(audit$root, c("raw/data.rds", "fallback.rds", "raw/data.rds")))
  expect_false(any(vapply(audit$diagnostics, function(x) x$code == "unsupported_call", FALSE)))
})
