test_that("cached summaries are independent of cache and project filesystem state", {
  root <- project(list(
    "main.R" = c('source("helper.R")', 'readRDS("input.rds")'),
    "helper.R" = 'readRDS("other.rds")'
  ))
  cache <- file.path(root, ".astr", "cache")
  baseline <- audit_project(root)
  cold <- audit_project(root, cache = cache)
  warm <- audit_project(root, cache = cache)
  expect_true(all(cache_status(cold) == "miss"))
  expect_true(all(cache_status(warm) == "hit"))
  expect_identical(without_audit_meta(baseline), without_audit_meta(cold))
  expect_identical(without_audit_meta(baseline), without_audit_meta(warm))

  writeLines('readRDS("updated.rds")', file.path(root, "helper.R"))
  file.create(file.path(root, "input.rds"))
  changed <- audit_project(root, cache = cache)
  expect_identical(cache_status(changed), c(helper.R = "miss", main.R = "hit"))
  expect_identical(without_audit_meta(changed), without_audit_meta(audit_project(root)))
  expect_true(any(vapply(changed$findings, `[[`, "", "code") == "existing_external_input"))
})

test_that("damaged summary files are replaced and old cache entries are bounded", {
  root <- project(list("a.R" = 'readRDS("a")'))
  cache <- file.path(root, ".astr", "cache")
  expected <- audit_project(root, cache = cache)
  entries <- function() list.files(cache, pattern = "[.]rds$", recursive = TRUE, full.names = TRUE)
  writeLines("broken", entries()[[1L]])
  recovered <- audit_project(root, cache = cache)
  expect_identical(cache_status(recovered), c(a.R = "corrupt"))
  expect_identical(without_audit_meta(expected), without_audit_meta(recovered))
  Sys.setFileTime(entries()[[1L]], Sys.time() - 60)
  writeLines('readRDS("b")', file.path(root, "a.R"))
  fresh <- audit_project(root, cache = cache, cache_limit = 1L)
  expect_length(entries(), 1L)
  expect_identical(cache_status(fresh), c(a.R = "miss"))
  expect_identical(cache_status(audit_project(root, cache = cache)), c(a.R = "hit"))
})

test_that("parallel preparation keeps ordering when an extensionless script is discovered", {
  root <- project(list(
    "a.R" = 'source("helper")',
    "z.R" = 'readRDS("z")',
    "helper" = 'saveRDS(1, "z")'
  ))
  cache <- file.path(root, ".astr", "cache")
  serial <- audit_project(root, jobs = 1L)
  cold <- audit_project(root, cache = cache, jobs = 4L)
  warm <- audit_project(root, cache = cache, jobs = 4L)
  expect_identical(without_audit_meta(serial), without_audit_meta(cold))
  expect_identical(without_audit_meta(serial), without_audit_meta(warm))
  expect_true(all(cache_status(cold) == "miss"))
  expect_true(all(cache_status(warm) == "hit"))
  expect_identical(warm$meta$nondeterministic$jobs, 4L)
})

test_that("summary workers return complete batches after another process was started", {
  skip_on_os("windows")
  root <- project(list(
    "a.R" = sprintf('saveRDS(x, "item-%03d")', 1:60),
    "b.R" = sprintf('readRDS("item-%03d")', 1:60),
    "c.R" = 'saveRDS(x, commandArgs(TRUE)[[1L]])'
  ))
  launch <- list(settings = list("c.R" = list(args = "out")))
  serial <- audit_project(root, launch = launch)
  expect_identical(processx::run(file.path(R.home("bin"), "Rscript"), "--version")$status, 0L)
  concurrent <- audit_project(root, launch = launch, jobs = 2L)
  expect_identical(without_audit_meta(concurrent), without_audit_meta(serial))
  expect_identical(concurrent$summary$io_candidates, 121L)
  expect_identical(concurrent$io[[121L]]$path$anchored_path, file.path(root, "out"))
})

test_that("scan and check cache options keep findings invariant", {
  root <- project(list("a.R" = 'readRDS("a")', "b.R" = 'readRDS("b")'))
  output <- tempfile(fileext = ".json")
  cache <- file.path(root, ".astr", "cache")
  expect_identical(astr_cli(c("scan", root, "--cache", cache, "--jobs", "4", "--output", output)), 0L)
  cold <- read_saved_audit(output)
  expect_identical(astr_cli(c("scan", root, "--no-cache", "--jobs", "1", "--output", output)), 0L)
  expect_identical(without_audit_meta(read_saved_audit(output)), without_audit_meta(cold))
  expect_identical(astr_cli(c("check", root, "--jobs", "4", "--output", output)), 1L)
  warm <- read_saved_audit(output)
  expect_true(all(cache_status(warm) == "hit"))
  expect_identical(astr_cli(c("check", root, "--no-cache", "--output", output)), 1L)
  expect_identical(without_audit_meta(read_saved_audit(output)), without_audit_meta(warm))
})

test_that("baseline and plan share scan caches without changing results", {
  root <- project(list("main.R" = 'saveRDS(1, "out.rds")'))
  cache <- file.path(root, ".astr", "cache")
  baseline <- file.path(root, ".astr", "baseline.json")
  plan <- file.path(root, ".astr", "plan.json")
  settings <- c("--cache", cache, "--cache-limit", "10", "--jobs", "1")
  expect_identical(astr_cli(c("baseline", root, settings, "--output", baseline)), 0L)
  saved_baseline <- read_saved_audit(baseline)
  saved_baseline$inputs <- audit_comparison_inputs(saved_baseline)
  expect_identical(saved_baseline, baseline_audit(root))
  expect_identical(astr_cli(c("plan", root, settings, "--output", plan)), 0L)
  saved <- read_saved_audit(plan)
  expect_identical(saved$audit$meta$nondeterministic$cache$scripts[[1L]]$status, "hit")
})
