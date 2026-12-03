test_that("cached programs preserve deferred assignment, source and IO operands", {
  root <- project(list(
    "main.R" = c(
      'source("config.R")',
      'p <- file.path(folder, "out.rds")',
      'saveRDS(x, p)',
      'custom_save(x, path = p)',
      'wrapper <- function(x, path) { if (flag) saveRDS(x, path) }'
    ),
    "config.R" = 'folder <- "results"'
  ))
  cache <- file.path(root, ".astr", "cache")
  audit_project(root, cache = cache)
  entries <- lapply(list.files(cache, recursive = TRUE, full.names = TRUE), readRDS)
  summaries <- stats::setNames(lapply(entries, `[[`, "summary"), vapply(entries, function(x) {
    x$summary$script$path
  }, ""))
  main <- summaries[["main.R"]]
  config <- summaries[["config.R"]]
  program <- main$program
  expect_identical(vapply(program, `[[`, "", "op"),
    c("source", "assign", "call", "call", "assign")
  )
  expect_identical(program[[1L]]$path, list(op = "literal", value = "config.R"))
  expect_identical(names(program[[4L]]$operand$arguments), c("", "path"))
  expect_identical(program[[5L]]$value$body[[1L]]$op, "block")

  local_binding <- config$program[[1L]]
  env <- stats::setNames(list(evaluate_path_operand(
    local_binding$value$operand, list(), config$shadows, 100L
  )), local_binding$name)
  reassigned <- program[[2L]]
  env[[reassigned$name]] <- evaluate_path_operand(reassigned$value$operand, env, main$shadows, 100L)
  expect_identical(
    evaluate_path_operand(program[[3L]]$path, env, main$shadows, 100L),
    known_value(file.path("results", "out.rds"))
  )
})

test_that("compiled operands share the path evaluator's limits and never run unknown calls", {
  for (expr in list(
    quote(paste0("part-", 1:2)), quote(if (ready) path else "fallback"),
    quote(file.path(, "p")), quote(seq_len(200L)), quote(custom_fun("path"))
  )) {
    env <- list(ready = known_value(TRUE), path = known_value("input.rds"))
    expect_identical(
      evaluate_path_operand(compile_path_operand(expr), env, character(), 100L),
      evaluate_value(expr, env, character(), 100L)
    )
  }
})
