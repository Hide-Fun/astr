test_that("baseline checks distinguish persistent, new and unresolved warnings", {
  root <- project(list("write.R" = c('saveRDS(1, "x.rds")', 'saveRDS(2, "x.rds")')))
  baseline_file <- file.path(root, ".astr", "baseline.json")
  expect_identical(astr_cli(c("baseline", root, "--output", baseline_file)), 0L)
  baseline <- read_saved_audit(baseline_file)
  expect_identical(check_audit(root)$exit_code, 1L)
  expect_identical(check_audit(root, baseline_file)$exit_code, 0L)
  expect_identical(check_audit(root, baseline, "any")$exit_code, 1L)
  expect_identical(check_audit(root, baseline, "none")$exit_code, 0L)

  baseline$findings[[1L]]$determination <- "undetermined"
  established <- check_audit(root, baseline)
  expect_identical(established$exit_code, 1L)
  expect_identical(established$warnings[[1L]]$transition, "determination_changed")

  baseline$inputs$policy_hash <- paste(rep("a", 32L), collapse = "")
  write_json_document(baseline, baseline_file)
  output <- file.path(root, ".astr", "check.json")
  expect_identical(
    astr_cli(c("check", root, "--baseline", baseline_file, "--fail-on", "none", "--output", output)),
    2L
  )
  incompatible <- read_saved_audit(output)
  expect_identical(incompatible$status, "incompatible")
  expect_identical(incompatible$reasons[[1L]]$field, "policy_hash")
})

test_that("check does not suppress a warning whose repeated IO identities changed", {
  root <- project(list("write.R" = rep('saveRDS(1, "x.rds")', 2L)))
  path <- file.path(root, "write.R")
  baseline <- baseline_audit(root)
  writeLines(c("# line shift", rep('saveRDS(1, "x.rds")', 2L)), path)
  expect_identical(check_audit(root, baseline)$exit_code, 0L)

  writeLines(c('saveRDS(1, "x.rds")', 'saveRDS(2, "x.rds")'), path)
  changed <- check_audit(root, baseline)
  expect_identical(changed$warnings[[1L]]$key, baseline$findings[[1L]]$key)
  expect_identical(changed$warnings[[1L]]$transition, "unmatched")
  expect_identical(changed$exit_code, 1L)
  expect_identical(check_audit(root, baseline, "none")$exit_code, 0L)
})

test_that("new checks fail only on established warnings and report invalid baselines", {
  root <- project(list("read.R" = 'readRDS("folder")'))
  dir.create(file.path(root, "folder"))
  result <- check_audit(root)
  expect_identical(result$exit_code, 0L)
  expect_identical(result$warnings[[1L]]$determination, "undetermined")
  expect_identical(check_audit(root, fail_on = "any")$exit_code, 1L)
  expect_identical(check_audit(root, list())$reasons, list(list(code = "invalid_baseline")))
  replay <- check_audit(root)
  replay$meta <- result$meta <- NULL
  expect_identical(replay, result)
})
test_that("saved equivalence settings match the same check settings", {
  root <- project(list("make.R" = 'saveRDS(1, "out.rds")'))
  baseline <- file.path(root, ".astr", "baseline.json")
  expect_identical(astr_cli(c("baseline", root, "--equivalence", "L0", "--output", baseline)), 0L)
  expect_identical(check_audit(root, baseline, cache = NULL, equivalence_levels = "L0")$exit_code, 0L)
  expect_identical(check_audit(root, baseline, cache = NULL, equivalence_levels = "L1")$exit_code, 2L)
})
test_that("baseline and check share static scan scope and expansion limits", {
  root <- project(list("make.R" = 'saveRDS(1, "out.rds")'))
  baseline <- file.path(root, ".astr", "baseline.json")
  output <- file.path(root, ".astr", "check.json")
  scope <- c("--exclude", "vendor", "--exclude", "scratch", "--max-expansions", "20")
  expect_identical(astr_cli(c("baseline", root, scope, "--output", baseline)), 0L)
  args <- c("check", root, "--baseline", baseline, "--no-cache", "--output", output)
  expect_identical(astr_cli(c(args, scope)), 0L)
  expect_identical(astr_cli(args), 2L)
})
