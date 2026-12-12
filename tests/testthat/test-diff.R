diff_categories <- function(result, type) {
  vapply(result$changes[[type]], `[[`, "", "classification", USE.NAMES = FALSE)
}

test_that("saved diffs classify graph and finding changes without scanning sources", {
  root <- project(list(
    "a.R" = 'saveRDS(1, "a.rds")',
    "b.R" = c('readRDS("a.rds")', 'saveRDS(2, "b.rds")')
  ))
  base <- tempfile(fileext = ".json")
  head <- tempfile(fileext = ".json")
  write_audit(audit_project(root), base)
  writeLines(c('readRDS("b.rds")', 'saveRDS(1, "a.rds")'), file.path(root, "a.R"))
  writeLines(c('readRDS("a.rds")', 'saveRDS(2, "b.rds")', 'saveRDS(3, "a.rds")'),
    file.path(root, "b.R")
  )
  write_audit(audit_project(root), head)
  same <- diff_audits(base, base)
  expect_true(all(unlist(lapply(names(same$changes), function(type) {
    diff_categories(same, type)
  })) == "unchanged"))
  expect_identical(diff_audits(base, head), diff_audits(base, head))
  changed <- diff_audits(base, head)
  expect_true("added" %in% diff_categories(changed, "cycle"))
  expect_true("added" %in% diff_categories(changed, "dependency"))
  expect_true("new" %in% vapply(changed$changes$finding, `[[`, "", "transition"))

  writeLines('readRDS(unresolved)', file.path(root, "b.R"))
  writeLines('readRDS("b.rds")', file.path(root, "a.R"))
  write_audit(audit_project(root), base)
  removed <- diff_audits(head, base)
  expect_true("removed" %in% diff_categories(removed, "dependency"))
  expect_true("removed" %in% diff_categories(removed, "cycle"))
  expect_true("resolved" %in% vapply(removed$changes$finding, `[[`, "", "transition"))
})

test_that("repetition and incompatible inputs are represented explicitly", {
  root <- project(list("write.R" = rep('saveRDS(1, "a.rds")', 2L)))
  base <- audit_project(root)
  path <- file.path(root, "write.R")
  writeLines(c("# shifted", rep('saveRDS(1, "a.rds")', 2L)), path)
  shifted <- diff_audits(base, audit_project(root))
  expect_identical(diff_categories(shifted, "io"), rep("unchanged", 2L))

  writeLines(rep('saveRDS(1, "a.rds")', 3L), path)
  head <- audit_project(root)
  ambiguous <- diff_audits(base, head)
  expect_identical(diff_categories(ambiguous, "io"), rep("unmatched", 5L))
  finding_categories <- diff_categories(ambiguous, "finding")
  expect_equal(sum(finding_categories == "unchanged"), 1L)
  expect_true(all(finding_categories[finding_categories != "unchanged"] == "unmatched"))

  head$inputs$rules_hash <- paste(rep("0", 32L), collapse = "")
  incompatible <- diff_audits(base, head)
  expect_identical(incompatible$status, "incompatible")
  expect_identical(incompatible$reasons, list(list(
    code = "comparison_input_changed", field = "rules_hash"
  )))
  base_file <- tempfile(fileext = ".json")
  head_file <- tempfile(fileext = ".json")
  output <- tempfile(fileext = ".json")
  write_audit(base, base_file)
  write_audit(head, head_file)
  expect_identical(astr_cli(c("diff", base_file, head_file, "--output", output)), 2L)
  expect_identical(read_saved_audit(output)$status, "incompatible")
})
test_that("audit filenames under .astr do not change comparison inputs", {
  root <- project(list("make.R" = 'saveRDS(1, "out.rds")'))
  base <- file.path(root, ".astr", "first.json")
  head <- file.path(root, ".astr", "second.json")
  expect_identical(astr_cli(c("scan", root, "--output", base)), 0L)
  expect_identical(astr_cli(c("scan", root, "--output", head)), 0L)
  previous <- read_saved_audit(base)
  expect_identical(as.list(previous$inputs$parameters$exclude), list(".astr"))
  expect_identical(diff_audits(base, head)$status, "completed")

  previous$inputs$parameters$exclude <- list(".astr", ".astr/first.json")
  expect_identical(diff_audits(previous, head)$status, "completed")
  previous$inputs$parameters$exclude <- list(".astr", "vendor")
  expect_identical(diff_audits(previous, head)$status, "incompatible")
})
