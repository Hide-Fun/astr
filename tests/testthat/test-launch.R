launch_example <- function() {
  list(
    settings = list("scripts/main.R" = list(
      args = list("report"), working_directory = "scripts",
      bindings = list(folder = "{root}/figures")
    )),
    path_helpers = list(
      project_root = list(formals = list(), path = "{root}"),
      p = list(formals = list("base", "..."), path = "{base}/{...}")
    ),
    wrappers = list(save_plot = list(
      formals = list("plot", "stem", "folder"), operation = "write", resource = "plot",
      paths = list("{folder}/{stem}.pdf", "{folder}/{stem}.png")
    ))
  )
}

test_that("launch declarations resolve paths without executing any target", {
  root <- project(list(
    "scripts/main.R" = c(
      'f <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)',
      'script <- normalizePath(sub("^--file=", "", f[[1L]]), winslash = "/", mustWork = TRUE)',
      'readLines("relative.txt")',
      'source(file.path(dirname(script), "config"))',
      'infile <- p(project_root(), "data", "x.csv")',
      'read.csv(infile)',
      'stop("never evaluated")',
      'save_plot(NULL, folder = folder, stem = commandArgs(TRUE)[[1]])'
    ),
    "scripts/config" = 'part <- "ok"',
    "consumer.R" = 'readRDS("figures/report.pdf")'
  ))
  settings <- launch_example()
  cache <- file.path(root, ".astr", "cache")
  cold <- audit_project(root, launch = settings, cache = cache)
  warm <- audit_project(root, launch = settings, cache = cache)
  expect_identical(without_audit_meta(cold), without_audit_meta(warm))
  expect_true(all(cache_status(warm) == "hit"))
  expect_true("scripts/config" %in% vapply(cold$scripts, `[[`, "", "path"))
  expect_identical(cold$symbols$source_links[[1]]$target, "scripts/config")
  actual <- vapply(cold$graph$files, function(file) file$match_path, "")
  expect_setequal(actual, file.path(root, c(
    "scripts/relative.txt", "scripts/config", "data/x.csv", "figures/report.pdf", "figures/report.png"
  )))
  expect_length(Filter(function(x) length(x$producers) > 0L, cold$graph$dependencies), 1L)
  expect_false(cold$coverage$target_code_executed)
  expect_false(dir.exists(file.path(root, "figures")))
  auto <- audit_project(root, cache = cache)
  expect_setequal(vapply(auto$scripts, function(x) x$path, ""),
                  c("scripts/main.R", "scripts/config", "consumer.R"))
  expect_false(any(vapply(auto$io, function(x) startsWith(x$rule, "launch::"), logical(1))))
  expect_identical(auto$io[[2L]]$path$anchored_path, file.path(root, "relative.txt"))
  plan <- plan_audit(root, launch = settings, cache = cache)
  run <- Filter(function(x) x$script == "scripts/main.R", plan$runs)[[1L]]
  expect_identical(run$args, list("report"))
  expect_identical(run$working_directory, "scripts")
  expect_error(plan_audit(root, launch = settings, settings = list("scripts/main.R" = list(args = "other"))),
               "conflict")
})

test_that("declarations are compared and unsupported bindings stay unknown", {
  root <- project(list("scripts/main.R" = c(
    'save_plot(NULL, dynamic_name(), folder)',
    'save_plot(NULL, commandArgs(TRUE)[[9]], folder)'
  )))
  spec <- launch_example()
  base <- baseline_audit(root, launch = spec)
  expect_identical(check_audit(root, base, launch = spec)$exit_code, 0L)
  spec$settings[[1L]]$args <- list("changed")
  expect_identical(check_audit(root, base, launch = spec)$exit_code, 2L)
  result <- audit_project(root, launch = spec)
  expect_length(result$graph$unresolved_io_ids, 2L)
  expect_length(result$graph$files, 0L)
  spec$wrappers$save_plot$paths <- list("{undeclared}/bad")
  expect_error(audit_project(root, launch = spec), "template")
  expect_error(audit_project(root, launch = list(settings = list(bad = list()))), "script")
})

test_that("a command line launch file works for every static audit consumer", {
  root <- project(list("scripts/main.R" = 'save_plot(NULL, "plot", folder)'))
  launch <- file.path(root, ".astr", "launch.json")
  write_json_document(launch_example(), launch)
  baseline <- file.path(root, ".astr", "baseline.json")
  output <- file.path(root, ".astr", "result.json")
  for (command in c("scan", "plan", "baseline", "check")) {
    args <- c(command, root, "--launch", launch, "--output", if (command == "baseline") baseline else output)
    if (command == "check") args <- c(args, "--baseline", baseline)
    expect_identical(astr_cli(args), 0L)
    if (command == "scan") expect_equal(read_saved_audit(output)$summary$graph_files, 2L)
  }
})

test_that("indexed bindings resolve native pipe inputs but never restore a changed path", {
  root <- project(list("scripts/main.R" = c(
    'readr::read_csv(items[[2]]) |> transform_data()',
    'folder <- Sys.getenv("dynamic_destination")',
    'unknown_call()',
    'save_plot(NULL, "plot", folder)'
  )))
  spec <- launch_example()
  spec$settings[[1L]]$bindings$items <- list("{root}/a.csv", "{root}/b.csv")
  report <- audit_project(root, launch = spec)
  expect_identical(report$io[[1L]]$path$anchored_path, file.path(root, "b.csv"))
  expect_equal(report$io[[2L]]$path$resolution, "unresolved")
  expect_true("launch_binding_conflict" %in% codes(report))
  expect_true("pipe_unsupported" %in% codes(report))
})

test_that("an indirect mutation does not restore a stale declared output", {
  root <- project(list("scripts/main.R" = "x <- 1"))
  launch <- launch_example()
  for (change in c('folder[1] <- "other"', 'folder <<- "other"', 'for (folder in "other") opaque()',
                   'assign("folder", x)', 'base::assign(destination, x)', 'rm(folder)',
                   'while (condition) folder <- "other"')) {
    writeLines(c(change, 'opaque()', 'saveRDS(1, folder)'), file.path(root, "scripts/main.R"))
    audit <- audit_project(root, launch = launch)
    expect_length(audit$graph$files, 0L)
    expect_true("launch_binding_conflict" %in% codes(audit))
    expect_identical(audit$io[[1L]]$path$resolution, "unresolved")
  }
  writeLines(c('assign("other", x)', 'opaque()', 'saveRDS(1, folder)'), file.path(root, "scripts/main.R"))
  expect_identical(audit_project(root, launch = launch)$io[[1L]]$path$anchored_path,
                   file.path(root, "figures"))
})

test_that("JSON task and launch declarations preserve object and array boundaries", {
  root <- project(list("main.R" = 'saveRDS(1,"out")'))
  index_audit(root)
  file <- file.path(root, ".astr", "declaration.json")
  writeLines('{"scripts":"main.R"}', file)
  expect_error(check_audit(root, intent = file), "array")
  writeLines('{"settings":{"main.R":[]}}', file)
  expect_error(audit_project(root, launch = file), "object")
  writeLines('{"settings":{"main.R":{"args":"one"}}}', file)
  expect_error(plan_audit(root, launch = file), "array")
  writeLines('{"settings":{"main.R":{}}}', file)
  expect_identical(audit_project(root, launch = file)$status, "completed")
  expect_identical(check_audit(root, intent = list(scripts = "main.R"))$exit_code, 0L)
})
