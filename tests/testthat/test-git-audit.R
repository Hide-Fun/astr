test_that("Git comparison uses committed files at a common audit root", {
  skip_if(Sys.which("git") == "")
  root <- project(list("main.R" = 'readRDS("input.rds")', "input.rds" = "one",
                       ".gitattributes" = "main.R export-ignore\ninput.rds export-subst"))
  git <- function(...) processx::run("git", c("-C", root, ...))
  git("init")
  git("add", "--", "main.R", "input.rds", ".gitattributes")
  commit <- function() git("-c", "user.name=Test", "-c", "user.email=test@example.org",
                           "-c", "commit.gpgsign=false", "commit", "-m", "fixture")
  commit()
  writeLines("$Format:%H$", file.path(root, "input.rds"))
  git("add", "--", "input.rds")
  commit()
  writeLines('saveRDS(1, "outside.rds")', file.path(root, "untracked.R"))

  result <- git_audit_snapshots(root, "HEAD^", "HEAD")
  expect_identical(vapply(result$head$scripts, `[[`, "", "path"), "main.R")
  input <- Filter(function(file) file$path == "input.rds", result$head$files)[[1L]]
  expect_identical(input$content_hash, unname(tools::md5sum(file.path(root, "input.rds")))[[1L]])
  diff <- diff_audits(result$base, result$head)
  expect_identical(diff$status, "completed")
  expect_true(any(vapply(diff$changes$file, function(x) x$classification == "modified", FALSE)))
  output <- tempfile(fileext = ".json")
  on.exit(unlink(output))
  expect_identical(astr_cli(c("impact", "--git", root, "HEAD^", "HEAD", "--output", output)), 0L)
  expect_identical(astr_cli(c("diff", "--git", root, "HEAD", "HEAD", "--output", output)), 0L)
  same <- read_saved_audit(output)
  expect_true(all(vapply(unlist(same$changes, recursive = FALSE),
                         function(x) x$classification == "unchanged", FALSE)))
})
