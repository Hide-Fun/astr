entry_prefix <- 'script <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[[1]]))'

test_that("entry inference follows markers and specializes functions without executing them", {
  root <- project(list(
    "marker.txt" = "root",
    "src/main.R" = c(entry_prefix,
      'source(file.path(dirname(script), "lib.R"))',
      'root <- locate(script)',
      'ids <- c(first = "A", second = "B")',
      'for (id in names(ids)) {',
      '  readRDS(file.path(root, ifelse(grepl("^first", id), "one", "two"), id))',
      '}',
      'save_all(root, "figure")',
      'file.create("forbidden")'),
    "src/lib.R" = c(
      'locate <- function(script, marker = "marker.txt") {',
      '  d <- dirname(script)',
      '  repeat {',
      '    if (file.exists(file.path(d, marker))) return(d)',
      '    p <- dirname(d)',
      '    if (identical(p, d)) stop("missing marker")',
      '    d <- p',
      '  }',
      '}',
      'save_all <- function(folder, stem) {',
      '  devices <- list(svg = foo, png = bar)',
      '  for (ext in names(devices)) {',
      '    saveRDS(1, file.path(folder, paste0(stem, ".", ext)))',
      '  }',
      '}')
  ))
  audit <- audit_project(root)
  paths <- vapply(audit$graph$files, function(x) x$match_path, "")
  expect_true(all(file.path(root, c("one/first", "two/second", "figure.png", "figure.svg")) %in% paths))
  expect_false(file.exists(file.path(root, "forbidden")))
  expect_length(Filter(function(x) startsWith(x$id, "inferred:"), audit$io), 1L)
  expect_true(any(vapply(audit$io, function(x) x$script == "src/lib.R" &&
                           length(x$path$unresolved) > 0L, logical(1))))
  index_audit(root)
  file.create(file.path(root, "src/marker.txt"))
  changed <- check_audit(root, changed = TRUE)
  full <- check_audit(root, full = TRUE)
  expect_identical(changed$changes, full$changes)
  expect_true("src/main.R" %in% unlist(changed$meta$nondeterministic$index$recomputed))
  expect_identical(focus_audit("path:src/figure.svg", root)$writer$determination, "holds")
})

test_that("a profile only associates commands in its branch", {
  root <- project(list("start.R" = c(entry_prefix,
    'args <- commandArgs(TRUE)',
    'modes <- c("plot", "report")',
    'if (!args[[1]] %in% modes) stop()',
    'mode <- args[[1]]',
    'exec <- function(cmd, args) system2(cmd, args)',
    'if (mode == "plot") exec("Rscript", "a.R") else exec("quarto", c("render", "."))'),
    "a.R" = 'stop("not invoked")'))
  file <- tempfile()
  expect_identical(astr_cli(c("infer", root, "--output", file)), 0L)
  routes <- jsonlite::fromJSON(file, simplifyVector = FALSE)$routes
  expect_length(routes, 2L)
  expect_identical(routes[[1]]$target, "a.R")
  expect_identical(routes[[2]]$profile, "report")
  expect_identical(routes[[2]]$command, "quarto")
})

test_that("evidence expires and unresolved reports retain undeclared arguments", {
  root <- project(list("a.R" = c(entry_prefix, "readRDS(commandArgs(TRUE)[[1]])")))
  input <- read_script_input("a.R", root)
  declaration <- list(settings = list(a.R = list(args = list("one"))),
    evidence = list(a.R = list(script = "a.R", md5 = input$script$md5, line = 2L, reason = "fixture")))
  file <- tempfile()
  jsonlite::write_json(declaration, file, auto_unbox = TRUE)
  out <- tempfile()
  expect_identical(astr_cli(c("validate-declarations", root, "--launch", file, "--output", out)), 0L)
  expect_identical(astr_cli(c("unresolved", root, "--target", "a.R", "--output", out)), 0L)
  expect_length(jsonlite::fromJSON(out, simplifyVector = FALSE)$items, 1L)
  writeLines("readRDS('other')", file.path(root, "a.R"))
  expect_error(audit_project(root, launch = file), "Stale evidence")
})

test_that("wrapper evidence checks its actual operation, location and signature", {
  root <- project(list("a.R" = c('persist <- function(p) saveRDS(1, p)', 'persist("out")')))
  report <- audit_project(root)
  pin <- list(script = "a.R", line = 1L, md5 = report$scripts[[1]]$md5, reason = "reviewed")
  launch <- list(settings = list(a.R = list()),
    wrappers = list(persist = list(formals = "p", operation = "write", paths = "{p}")),
    evidence = list(a.R = pin, persist = c(pin, list(definition_hash = report$definitions[[1]]$content_hash))))
  expect_silent(static_session(root, launch = launch))
  launch$wrappers$persist$operation <- "read"
  expect_error(static_session(root, launch = launch), "operations")
  launch$wrappers$persist$formals <- c("p", "extra")
  expect_error(static_session(root, launch = launch), "formals")
})

test_that("unresolved effects survive reassignment and indirect mutation", {
  for (mutation in c('dest[1] <- opaque()', 'dest <- opaque()', 'assign("dest", opaque())',
                     'change <- function() dest <<- opaque(); change()')) {
    root <- project(list("a.R" = c(entry_prefix, 'dest <- dirname(script)', mutation,
                                   'saveRDS(1, file.path(dest, "x"))')))
    expect_length(audit_project(root)$io[[1L]]$path$candidates, 0L)
  }
})

test_that("a native pipe preserves the input of a sourced function", {
  root <- project(list(
    "a.R" = c(entry_prefix, 'source(file.path(dirname(script), "b.R"))',
              'NULL |> helper(dirname(script))'),
    "b.R" = c('helper <- function(data, dir) {',
              '  readRDS(file.path(dir, "input.rds")) |> identity()', '}')))
  paths <- vapply(audit_project(root)$graph$files, function(x) x$match_path, "")
  expect_true(file.path(root, "input.rds") %in% paths)
})
