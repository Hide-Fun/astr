test_that("the installed command emits JSON, strict status, and separate errors", {
  root <- project(list("input.R" = 'readRDS(dynamic_path)'))
  entry <- system.file("exec", "astr", package = "astr", mustWork = TRUE)
  run <- function(args) {
    out <- tempfile()
    err <- tempfile()
    status <- system2(
      file.path(R.home("bin"), "Rscript"),
      c("--vanilla", shQuote(entry), vapply(args, shQuote, "")),
      stdout = out,
      stderr = err
    )
    list(
      status = status,
      out = readLines(out, warn = FALSE),
      err = readLines(err, warn = FALSE)
    )
  }
  normal <- run(c("scan", root))
  expect_equal(normal$status, 0L)
  expect_length(normal$err, 0L)
  report <- jsonlite::fromJSON(
    paste(normal$out, collapse = "\n"),
    simplifyVector = FALSE
  )
  expect_equal(report$io[[1]]$path$reason, "unbound_symbol")
  strict <- run(c("scan", root, "--strict"))
  expect_equal(strict$status, 1L)
  expect_identical(strict$out, normal$out)
  invalid <- run(c("scan", root, "--typo"))
  expect_equal(invalid$status, 2L)
  expect_length(invalid$out, 0L)
  expect_match(invalid$err, "astr:")
  limited <- run(c("scan", root, "--max-expansions", "3"))
  expect_equal(limited$status, 0L)
  expect_equal(
    jsonlite::fromJSON(paste(
      limited$out,
      collapse = "\n"
    ))$configuration$max_expansions,
    3L
  )
  expect_equal(run(c("scan", root, "--max-expansions", "invalid"))$status, 2L)
  output <- file.path(root, ".astr", "audit.json")
  saved <- run(c("scan", root, "--output", output))
  expect_equal(saved$status, 0L)
  expect_length(saved$out, 0L)
  expect_true(file.exists(output))
  again <- run(c("scan", root, "--output", output))
  expect_equal(again$status, 0L)
  saved_report <- jsonlite::fromJSON(output, simplifyVector = FALSE)
  expect_false(any(vapply(
    saved_report$files,
    function(x) grepl("audit.json", x$path, fixed = TRUE),
    logical(1)
  )))

  external <- project(list(
    "main.R" = 'readRDS("raw.rds")',
    "raw.rds" = "existing input"
  ))
  expect_equal(run(c("scan", external, "--strict"))$status, 0L)
  collision <- project(list(
    "a.R" = 'saveRDS(x, "same.rds")',
    "b.R" = 'saveRDS(y, "same.rds")'
  ))
  warning <- run(c("scan", collision, "--strict"))
  expect_equal(warning$status, 1L)
  expect_length(warning$err, 0L)
  graph_report <- jsonlite::fromJSON(
    paste(warning$out, collapse = "\n"),
    simplifyVector = FALSE
  )
  expect_equal(graph_report$findings[[1L]]$code, "multiple_writer_candidates")
  expect_length(graph_report$graph$files, 1L)
  expect_equal(run(c("scan", collision))$status, 0L)
  expect_false(file.exists(file.path(collision, "same.rds")))

  execution_root <- project(list(
    "main.R" = c(
      'stopifnot(identical(commandArgs(trailingOnly = TRUE), "test arg"))',
      'saveRDS(7, "result.rds")'
    )
  ))
  config <- tempfile(fileext = ".json")
  jsonlite::write_json(
    list(settings = list(main.R = list(args = list("test arg")))),
    config,
    auto_unbox = TRUE
  )
  plan_file <- tempfile(fileext = ".json")
  planned <- run(c(
    "plan",
    execution_root,
    "--output",
    plan_file,
    "--config",
    config,
    "--timeout",
    "5"
  ))
  expect_equal(planned$status, 0L)
  expect_length(planned$out, 0L)
  expect_length(planned$err, 0L)
  plan <- jsonlite::fromJSON(plan_file, simplifyVector = FALSE)
  expect_equal(plan$type, "execution_plan")
  expect_equal(plan$runs[[1L]]$args, list("test arg"))
  expect_equal(plan$runs[[1L]]$timeout_seconds, 5)
  expect_false(file.exists(file.path(execution_root, "result.rds")))
  expect_equal(run(c("run", plan_file))$status, 2L)
  if (Sys.info()[["sysname"]] == "Darwin") {
    destination <- tempfile("astr-cli-run-")
    executed <- run(c("run", plan_file, "--output-dir", destination))
    expect_equal(executed$status, 0L)
    expect_equal(readRDS(file.path(destination, "workspace", "result.rds")), 7)
    expect_false(file.exists(file.path(execution_root, "result.rds")))
    runtime <- jsonlite::fromJSON(
      file.path(destination, "audit.json"),
      simplifyVector = FALSE
    )
    expect_equal(runtime$mode, "runtime")
    expect_equal(runtime$runtime$runs[[1L]]$status, "succeeded")
    failed_root <- project(list("main.R" = 'stop("expected target failure")'))
    failed_plan <- tempfile(fileext = ".json")
    expect_equal(
      run(c("plan", failed_root, "--output", failed_plan))$status,
      0L
    )
    failed_output <- tempfile("astr-cli-failed-")
    expect_equal(
      run(c("run", failed_plan, "--output-dir", failed_output))$status,
      1L
    )
    expect_true(file.exists(file.path(failed_output, "audit.json")))
  }
})

test_that("audit commands share repeatable filters and singleton validation", {
  root <- project(list("--entry.R" = 'readRDS("input.rds")', "other.R" = 'readRDS("other.rds")'))
  baseline <- tempfile(fileext = ".json")
  run <- function(args) {
    out <- capture.output(status <- astr_cli(args))
    list(status = status, out = out)
  }
  filters <- c("--include=--entry.R", "--exclude", "other.R", "--exclude=unused.R", "--no-cache")
  scan <- run(c("scan", root, filters))
  expect_identical(scan$status, 0L)
  scripts <- jsonlite::fromJSON(paste(scan$out, collapse = "\n"), simplifyVector = FALSE)$scripts
  expect_identical(vapply(scripts, `[[`, "", "path"), "--entry.R")
  expect_identical(run(c("plan", root, filters))$status, 0L)
  expect_identical(run(c("baseline", root, filters, "--output", baseline))$status, 0L)
  expect_identical(run(c("check", root, filters, "--baseline", baseline))$status, 0L)
  for (command in c("scan", "plan", "baseline", "check")) {
    expect_identical(run(c(command, root, "--max-expansions", "10", "--max-expansions=20"))$status, 2L)
    expect_identical(run(c(command, root, "--cache", "cache", "--no-cache"))$status, 2L)
    expect_identical(run(c(command, root, "--include", "--no-cache"))$status, 2L)
  }
})
