source_value_outputs <- function(audit, script = "main.R") {
  Filter(function(x) x$script == script && x$resource == "data", audit$io)
}

test_that("resolved source values update graph paths using cached caller summaries", {
  root <- project(list(
    "config.R" = 'folder <- "before"',
    "main.R" = c('source("config.R")', 'path <- file.path(folder, "data.rds")', 'saveRDS(x, path)'),
    "reader.R" = 'readRDS("after/data.rds")'
  ))
  cache <- file.path(root, ".astr", "cache")
  base <- audit_project(root, cache = cache)
  base_io <- source_value_outputs(base)[[1L]]
  expect_identical(base_io$path$anchored_path, file.path(base$root, "before/data.rds"))
  writeLines('folder <- "after"', file.path(root, "config.R"))
  head <- audit_project(root, cache = cache)
  after_io <- source_value_outputs(head)[[1L]]
  expect_identical(after_io$key, base_io$key)
  expect_identical(after_io$path$anchored_path, file.path(head$root, "after/data.rds"))
  cache_records <- head$meta$nondeterministic$cache$scripts
  main <- Filter(function(x) x$path == "main.R", cache_records)[[1L]]
  expect_identical(main$status, "hit")
  expect_true(any(vapply(head$graph$dependencies, function(x) {
    x$input_status == "producer_candidates"
  }, logical(1))))
  expect_false(any(vapply(head$diagnostics, function(x) {
    x$script == "main.R" && x$code == "unbound_symbol"
  }, logical(1))))
  uncached <- audit_project(root)
  head$meta <- uncached$meta <- NULL
  expect_identical(head, uncached)
})

test_that("source transfer is bounded by order, context and known final state", {
  root <- project(list(
    "inner.R" = 'folder <- "nested"',
    "config.R" = 'source("inner.R")',
    "main.R" = c('source("config.R")', 'readRDS(file.path(folder, "data.rds"))')
  ))
  deterministic <- audit_project(root)
  expect_identical(
    source_value_outputs(deterministic)[[1L]]$path$anchored_path,
    file.path(deterministic$root, "nested/data.rds")
  )

  config <- file.path(root, "config.R")
  writeLines(c('source("inner.R")', 'unknown_effect()'), config)
  incomplete <- audit_project(root)
  expect_length(source_value_outputs(incomplete)[[1L]]$path$candidates, 0L)

  writeLines('source("inner.R", local = private_env)', config)
  unknown_environment <- audit_project(root)
  expect_length(source_value_outputs(unknown_environment)[[1L]]$path$candidates, 0L)

  writeLines('if (flag) source("inner.R")', config)
  conditional <- audit_project(root)
  expect_length(source_value_outputs(conditional)[[1L]]$path$candidates, 0L)

  writeLines('source("main.R")', config)
  cyclic <- audit_project(root)
  expect_length(source_value_outputs(cyclic)[[1L]]$path$candidates, 0L)
})

test_that("literal source calls after an import still discover extensionless configs", {
  root <- project(list(
    "first" = 'part <- "ready"',
    "second" = 'filename <- paste0(part, ".rds")',
    "main.R" = c('source("first")', 'source("second")', 'readRDS(filename)')
  ))
  audit <- audit_project(root)
  expect_setequal(vapply(audit$scripts, `[[`, "", "path"), c("first", "main.R", "second"))
  expect_identical(
    source_value_outputs(audit)[[1L]]$path$anchored_path,
    file.path(audit$root, "ready.rds")
  )
})

test_that("native pipeline paths resolve after source propagation", {
  root <- project(list(
    "config.R" = 'folder <- "raw"',
    "main.R" = c(
      'source("config.R")',
      'folder |> file.path("first.rds") |> readRDS()',
      'readRDS(folder |> file.path("second.rds"))'
    )
  ))
  audit <- audit_project(root)
  reads <- Filter(function(io) io$resource == "data", audit$io)
  expect_identical(vapply(reads, function(io) io$path$anchored_path, ""),
                   file.path(audit$root, c("raw/first.rds", "raw/second.rds")))
  expect_false(any(vapply(audit$diagnostics, function(x) x$code == "pipe_unsupported", FALSE)))
})

test_that("bounded helpers evaluate paths using bindings from source", {
  root <- project(list(
    "config.R" = c('folder <- "raw"', 'make_path <- function(name = "input") {',
                   '  file.path(folder, paste0(name, ".rds"))', '}'),
    "main.R" = c('source("config.R")', 'readRDS(make_path())',
                 'local_path <- function(path) file.path(path, "local.rds")',
                 'readRDS(local_path(folder))')
  ))
  result <- audit_project(root)
  reads <- Filter(function(io) io$resource == "data", result$io)
  expect_identical(vapply(reads, function(io) io$path$anchored_path, ""),
                   file.path(result$root, c("raw/input.rds", "raw/local.rds")))
})

test_that("simple magrittr pipelines use source bindings without ignoring a rebound operator", {
  root <- project(list(
    "config.R" = 'folder <- "raw"',
    "main.R" = c(
      'source("config.R")',
      'folder %>% file.path("first.rds") %>% readRDS()',
      'readRDS(folder %>% file.path("second.rds"))'
    )
  ))
  result <- audit_project(root)
  reads <- Filter(function(io) io$resource == "data", result$io)
  expect_identical(vapply(reads, function(io) io$path$anchored_path, ""),
                   file.path(result$root, c("raw/first.rds", "raw/second.rds")))
  cat('\n`%>%` <- function(x, y) "unrelated"\n',
      file = file.path(root, "config.R"), append = TRUE)
  result <- audit_project(root)
  reads <- Filter(function(io) io$resource == "data", result$io)
  expect_true(all(vapply(reads, function(io) is.null(io$path$anchored_path), FALSE)))
})
