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

test_that("filesystem searches record their scope without inventing file reads", {
  root <- project(list("main.R" = c(
    'p <- "raw/known.rds"',
    'matches <- list.files("raw", pattern = "[.]rds$")',
    'Sys.glob(c("raw/*.rds", "backup/*.rds"))',
    'dir(pattern = "notes")',
    'readRDS(p)'
  )))
  audit <- audit_project(root)
  search <- Filter(function(io) io$resource == "search", audit$io)
  expect_identical(vapply(search, function(io) io$path$candidates[[1L]]$value, ""),
                   c("raw", "raw/*.rds", "."))
  expect_match(search[[1L]]$call, 'pattern = "[.]rds$"', fixed = TRUE)
  expect_identical(search[[2L]]$path$candidates[[2L]]$value, "backup/*.rds")
  expect_length(audit$graph$dependencies, 1L)
  expect_identical(audit$io[[4L]]$path$anchored_path, file.path(audit$root, "raw/known.rds"))
})

test_that("unlink retains deletion targets without creating data-flow edges", {
  root <- project(list("main.R" = c(
    'unlink(c("out/old.rds", "scratch/*.csv"), recursive = TRUE)',
    'readRDS("out/old.rds")'
  ), "out/old.rds" = "sentinel"))
  audit <- audit_project(root)
  deletion <- audit$io[[1L]]
  expect_identical(deletion$operation, "delete")
  expect_identical(vapply(deletion$path$candidates, `[[`, "", "value"),
                   c("out/old.rds", "scratch/*.csv"))
  expect_identical(readLines(file.path(root, "out/old.rds")), "sentinel")
  expect_length(audit$graph$dependencies, 1L)
  expect_length(audit$graph$dependencies[[1L]]$producers, 0L)
  expect_false(any(vapply(audit$graph$accesses[1:2], `[[`, FALSE, "contributes")))
})

test_that("copy and rename preserve source and destination candidates", {
  root <- project(list("main.R" = c(
    'file.copy(to = "archive", from = c("x.csv", "y.csv"))',
    'base::file.rename(c("a.csv", "b.csv"), c("c.csv", "d.csv"))',
    'file.copy("x.csv", get_destination())',
    'readRDS("c.csv")'
  )))
  audit <- audit_project(root)
  expect_identical(vapply(audit$io, `[[`, "", "operation"), c("copy", "move", "copy", "read"))
  values <- function(path) vapply(path$candidates, `[[`, "", "value")
  expect_identical(values(audit$io[[1L]]$path), c("x.csv", "y.csv"))
  expect_identical(values(audit$io[[1L]]$destination), "archive")
  expect_identical(values(audit$io[[2L]]$destination), c("c.csv", "d.csv"))
  expect_true(audit$io[[3L]]$id %in% audit$graph$unresolved_io_ids)
  expect_false(any(vapply(audit$graph$accesses, function(access) {
    access$operation %in% c("copy", "move") && access$contributes
  }, FALSE)))
})

test_that("transfer wrappers do not emit incomplete derived operations", {
  root <- project(list("main.R" = c(
    'archive <- function(p, dest) file.copy(p, dest)',
    'archive("a.csv", "archive")'
  )))
  audit <- audit_project(root)
  expect_length(audit$io, 1L)
  expect_identical(audit$io[[1L]]$operation, "copy")
  expect_type(audit$io[[1L]]$destination, "list")
})
