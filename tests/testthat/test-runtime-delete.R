test_that("confirmed unlink advances the file history to an absent version", {
  runtime_macos()
  root <- project(list("main.R" = c(
    'saveRDS(1, "target.rds")',
    'stopifnot(identical(unlink("target.rds"), 0L))',
    'try(readRDS("target.rds"), silent = TRUE)',
    'file.create("glob.rds")',
    'unlink("glob.*")'
  )))
  result <- run_audit(plan_audit(root), tempfile())
  expect_identical(result$runtime$runs[[1L]]$status, "succeeded")
  deletions <- Filter(function(x) x$operation == "delete", result$runtime$operations)
  expect_identical(vapply(deletions, `[[`, "", "effect"), c("delete", "unknown"))
  versions <- Filter(function(x) x$kind == "delete", result$runtime$versions)
  expect_length(versions, 1L)
  expect_false(versions[[1L]]$state$exists)
  expect_identical(result$runtime$dependencies[[1L]]$candidate_version_ids, list(versions[[1L]]$id))
})
