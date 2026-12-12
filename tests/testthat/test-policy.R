test_that("policy resolves ownership and gives readonly precedence", {
  root <- project(list(
    "make.R" = 'saveRDS(x, "out/result.rds")',
    "other.R" = c('saveRDS(x, "out/result.rds")', 'saveRDS(x, "out/private/a.rds")')
  ))
  absent <- audit_project(root)
  owner <- Filter(function(x) x$code == "non_owner_writer", absent$findings)
  baseline <- baseline_audit(root)
  expect_length(owner, 3L)
  expect_true(all(vapply(owner, function(x) {
    x$determination == "undetermined" && identical(x$resolves_with, list(
      input = "policy", pointer = "/owners"
    ))
  }, logical(1))))
  dir.create(file.path(root, ".astr"))
  path <- file.path(root, ".astr", "policy.json")
  writeLines('{
    "owners": {"out/": ["other.R"], "out/result.rds": ["make.R"]},
    "readonly": ["out/private/"]
  }', path)
  result <- audit_project(root)
  owner <- Filter(function(x) x$code == "non_owner_writer", result$findings)
  expect_identical(owner[[1L]]$scripts, list("other.R"))
  expect_identical(owner[[1L]]$determination, "holds")
  expect_setequal(vapply(Filter(function(x) x$code == "non_owner_writer", result$evaluations),
                        `[[`, "", "determination"), c("holds", "not_holds"))
  readonly <- Filter(function(x) x$code == "readonly_write", result$findings)
  expect_length(readonly, 1L)
  expect_identical(readonly[[1L]]$determination, "holds")
  expect_identical(result$inputs$policy_hash, unname(tools::md5sum(path))[[1L]])
  checked <- check_audit(root, baseline, cache = NULL)
  expect_identical(checked$exit_code, 2L)
  expect_identical(checked$reasons[[1L]]$field, "policy_hash")
})

test_that("policy uses declared flows and target ancestors", {
  root <- project(list(
    "prepare.R" = c('readRDS("raw/a.rds")', 'saveRDS(x, "work/a.rds")'),
    "report.R" = c('readRDS("work/a.rds")', 'saveRDS(x, "out/report.rds")'),
    "scratch.R" = 'saveRDS(x, "work/scratch.rds")',
    ".astr/policy.json" = '{
      "owners": {},
      "readonly": [],
      "layers": {"raw": ["raw/"], "work": ["work/"], "out": ["out/"]},
      "allowed_flows": [{"from": "raw", "to": "work"}],
      "targets": ["out/report.rds"],
      "entrypoints": ["report.R"],
      "forbid_equivalence": ["L1"]
    }'
  ))
  result <- audit_project(root)
  held <- function(code) Filter(function(x) x$code == code && x$determination == "holds", result$findings)
  expect_identical(held("disallowed_flow")[[1L]]$scripts, list("report.R"))
  expect_length(held("disallowed_flow"), 1L)
  expect_identical(held("unconsumed_output")[[1L]]$scripts, list("scratch.R"))
  expect_length(held("unconsumed_output"), 1L)
  expect_length(held("not_contributing_to_target"), 2L)
  expect_true(all(vapply(held("not_contributing_to_target"), function(x) {
    identical(x$scripts, list("scratch.R"))
  }, logical(1))))
  expect_identical(audit_project(root), result)
  discover <- scan_project
  local_mocked_bindings(scan_project = function(...) {
    inventory <- discover(...)
    inventory$scripts <- rev(inventory$scripts)
    inventory
  }, .package = "astr")
  expect_identical(audit_project(root), result)
  path <- file.path(root, "report.R")
  writeLines(c("# Shift source positions", readLines(path)), path)
  expect_identical(vapply(audit_project(root)$evaluations, `[[`, "", "key"),
                   vapply(result$evaluations, `[[`, "", "key"))
})

test_that("policy rejects ambiguous declarations and invalid inputs", {
  root <- project(list(".astr/policy.json" = '{"layers":{"a":["out/"],"b":["out/"]}}'))
  path <- file.path(root, ".astr", "policy.json")
  expect_error(audit_project(root), "/layers.*multiple")
  writeLines('{"owners":{"../out":["make.R"]}}', path)
  expect_error(audit_project(root), "/owners.*invalid")
  writeLines('{"allowed_flows":[{"from":"raw","to":"out"}]}', path)
  expect_error(audit_project(root), "/allowed_flows")
  writeLines('{"forbid_equivalence":["L3"]}', path)
  expect_error(audit_project(root), "/forbid_equivalence")
})

test_that("entrypoint dependencies follow source and producer edges", {
  root <- project(list(
    "main.R" = c('source("helper.R")', 'readRDS("data.rds")'),
    "helper.R" = 'x <- 1',
    "producer.R" = 'saveRDS(1, "data.rds")',
    "other.R" = 'x <- 2',
    ".astr/policy.json" = '{"entrypoints":["main.R"]}'
  ))
  outside <- function() Filter(function(x) {
    x$code == "outside_entrypoint_dependencies"
  }, audit_project(root)$findings)
  findings <- outside()
  expect_length(findings, 1L)
  expect_identical(findings[[1L]]$scripts, list("other.R"))
  expect_identical(findings[[1L]]$determination, "holds")
  cat('\nsource(dynamic_path)\n', file = file.path(root, "main.R"), append = TRUE)
  findings <- outside()
  expect_length(findings, 1L)
  expect_identical(findings[[1L]]$scripts, list("other.R"))
  expect_identical(findings[[1L]]$determination, "undetermined")
})
