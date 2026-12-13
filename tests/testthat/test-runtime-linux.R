test_that("Linux protects the source copy and denies worker socket creation", {
  skip_if(Sys.info()[["sysname"]] != "Linux")
  skip_if(Sys.which("bwrap") == "" || Sys.which("python3") == "")
  root <- project(list("main.R" = c(
    'stopifnot(file.create("within.txt"))',
    'stopifnot(!suppressWarnings(file.create(commandArgs(TRUE)[[1L]])))',
    'probe <- "import errno, socket, sys\\ntry: socket.socket(socket.AF_UNIX)\\nexcept OSError as error: sys.exit(0 if error.errno == errno.EPERM else 2)\\nsys.exit(1)"',
    'status <- system2("python3", c("-I", "-c", shQuote(probe)), stdout = FALSE, stderr = FALSE)',
    'stopifnot(status == 0L)'
  )))
  outside <- file.path(root, "must-not-exist.txt")
  plan <- plan_audit(root, settings = list("main.R" = list(args = outside)))
  expect_identical(plan$execution$protection, "linux_bubblewrap")
  result <- run_audit(plan, tempfile("astr-linux-"))
  expect_identical(result$runtime$runs[[1L]]$status, "succeeded",
                   info = result$runtime$runs[[1L]]$reason)
  expect_true(file.exists(file.path(result$runtime$workspace, "within.txt")))
  expect_false(file.exists(outside))
})

test_that("Linux timeout stops child processes before the next entry", {
  skip_if(Sys.info()[["sysname"]] != "Linux")
  skip_if(Sys.which("bwrap") == "" || Sys.which("python3") == "")
  root <- project(list(
    "first.R" = c(
      'system2("env", c("-i", "sh", "-c", shQuote("touch child-started; sleep 5; touch child-survived")), wait = FALSE)',
      'Sys.sleep(30)'
    ),
    "second.R" = c('Sys.sleep(5)', 'stopifnot(!file.exists("child-survived"))')
  ))
  plan <- plan_audit(root, order = c("first.R", "second.R"))
  plan$runs[[1L]]$timeout_seconds <- 3
  result <- run_audit(plan, tempfile("astr-linux-timeout-"))
  expect_identical(vapply(result$runtime$runs, `[[`, "", "status"), c("timed_out", "succeeded"))
  expect_true(file.exists(file.path(result$runtime$workspace, "child-started")))
  expect_false(file.exists(file.path(result$runtime$workspace, "child-survived")))
})
