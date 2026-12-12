test_that("inventory includes archived, hidden, and untracked scripts without executing them", {
  root <- project(list(
    "main.R" = c(
      'writeLines("executed", "SENTINEL")',
      'stop("do not execute")'
    ),
    "archive/old.r" = 'readRDS("old.rds")',
    ".hidden.R" = 'read.csv("data.csv")',
    ".gitignore" = "archive/",
    "data.csv" = "x,y",
    ".git/internal.R" = 'stop("git")',
    ".astr/generated.R" = 'stop("output")',
    "skip/other.R" = 'stop("excluded")'
  ))
  before <- list.files(root, recursive = TRUE, all.files = TRUE)
  result <- audit_project(root, exclude = "skip")
  expect_equal(
    vapply(result$scripts, `[[`, "", "path"),
    c(".hidden.R", "archive/old.r", "main.R")
  )
  expect_false(file.exists(file.path(root, "SENTINEL")))
  expect_equal(list.files(root, recursive = TRUE, all.files = TRUE), before)
  expect_true("data.csv" %in% vapply(result$files, `[[`, "", "path"))
  expect_equal(length(result$exclusions), 3L)
  expect_false(result$coverage$target_code_executed)
})

test_that("non-ASCII source and input filenames can be inventoried", {
  root <- project(list(
    "入力/測定.csv" = "value",
    "入力/標本.csv" = "other",
    "解析.R" = 'readLines("入力/測定.csv")'
  ))
  result <- audit_project(root)
  expect_equal(vapply(result$scripts, `[[`, "", "path"), "解析.R")
  expect_setequal(
    vapply(result$files, `[[`, "", "path"),
    c("入力/測定.csv", "入力/標本.csv", "解析.R")
  )
  expect_equal(result$io[[1L]]$path$literal, "入力/測定.csv")
})

test_that("worktrees are excluded from discovery, explicit includes, and source following", {
  root <- project(list(
    "main.R" = 'source("nested/.worktrees/branch/helper")',
    ".worktree/branch/main.R" = 'stop("not a project script")',
    "nested/.worktrees/branch/main.R" = 'stop("not a project script")',
    "nested/.worktrees/branch/helper" = 'stop("not a project source")',
    ".worktree.R" = 'readRDS("input.rds")',
    ".worktrees-backup/keep.R" = 'readRDS("input.rds")'
  ))
  result <- audit_project(root, include = "nested/.worktrees/branch/helper")
  expect_setequal(
    vapply(result$scripts, `[[`, "", "path"),
    c("main.R", ".worktree.R", ".worktrees-backup/keep.R")
  )
  expect_false(any(grepl(
    "(^|/)\\.worktrees?/",
    vapply(result$files, `[[`, "", "path")
  )))
  worktree_exclusions <- Filter(function(item) item$rule == "worktree", result$exclusions)
  expect_setequal(
    vapply(worktree_exclusions, `[[`, "", "path"),
    c(".worktree", "nested/.worktrees", "nested/.worktrees/branch/helper")
  )
  expect_true("source_excluded" %in% codes(result))
})

test_that("literal calls carry exact source spans and never claim runtime evidence", {
  root <- project(list(
    "main.R" = c(
      '# readRDS("comment.rds")',
      '\tutils::read.csv("入力.csv")',
      'saveRDS(',
      '  x, file = "fit.rds")',
      'readRDS("one"); readRDS("two")',
      'grDevices::pdf("figure.pdf")'
    )
  ))
  result <- audit_project(root)
  expect_equal(
    paths(result),
    c("入力.csv", "fit.rds", "one", "two", "figure.pdf")
  )
  expect_equal(
    result$io[[1]]$location,
    list(line = 2L, column = 9L, end_line = 2L, end_column = 33L)
  )
  expect_equal(result$io[[2]]$location$end_line, 4L)
  expect_equal(
    vapply(result$io[3:4], function(x) x$location$column, 1L),
    c(1L, 17L)
  )
  expect_true(all(vapply(
    result$io,
    function(x) identical(x$execution, "not_observed"),
    logical(1)
  )))
  expect_equal(result$io[[1]]$path$anchored_path, file.path(root, "入力.csv"))
})

test_that("parsing failures and unreadable sources do not discard other scripts", {
  root <- project(list("broken.R" = 'saveRDS(', "ok.R" = 'readRDS("ok.rds")'))
  result <- audit_project(root, include = "missing.R")
  expect_equal(
    vapply(result$scripts, `[[`, "", "status"),
    c("parse_error", "read_error", "parsed")
  )
  expect_equal(paths(result), "ok.rds")
  expect_true(all(c("parse_error", "file_unreadable") %in% codes(result)))
  expect_equal(result$status, "completed")
  expect_equal(result$summary$scripts_unparsed, 2L)
})

test_that("argument matching handles named and positional paths conservatively", {
  root <- project(list(
    "main.R" = c(
      'saveRDS(file = "one.rds", x)',
      'utils::write.csv(row.names = FALSE, x, "two.csv")',
      'save(x, file = "three.RData")',
      'save(x, "not-a-path")',
      'read.csv(f = "ambiguous.csv")',
      'readRDS(...)',
      'saveRDS(x, , file = "duplicate.rds")'
    )
  ))
  result <- audit_project(root)
  expect_equal(paths(result)[1:3], c("one.rds", "two.csv", "three.RData"))
  expect_true(all(is.na(paths(result)[4:7])))
  expect_true(all(
    c("path_argument_omitted", "argument_matching_unresolved") %in%
      codes(result)
  ))
})

test_that("simple path expressions resolve and unsupported expressions remain explicit", {
  root <- project(list(
    "main.R" = c(
      'p <- "value.rds"',
      'readRDS(p)',
      'read.csv(file.path("data", "x.csv"))',
      'png("plot-%03d.png")',
      'readRDS({ writeLines("executed", "SENTINEL"); "x.rds" })',
      'readRDS("https://example.invalid/data")'
    )
  ))
  result <- audit_project(root)
  expect_true(all(
    c(
      "unsupported_path_expression",
      "filename_template",
      "non_local_or_environment_path"
    ) %in%
      codes(result)
  ))
  expect_false(file.exists(file.path(root, "SENTINEL")))
  expect_equal(result$io[[1]]$path$anchored_path, file.path(root, "value.rds"))
  expect_equal(
    result$io[[2]]$path$anchored_path,
    file.path(root, "data", "x.csv")
  )
})

test_that("shadowing does not create a false known IO operation", {
  root <- project(list(
    "main.R" = c(
      'readRDS <- function(x) x',
      'readRDS("not-a-file")',
      'f <- function(saveRDS) saveRDS(x, "also-not-a-file")',
      'base::readRDS("known.rds")',
      'get("writer")("unknown")',
      '(if (TRUE) readRDS else identity)("computed")'
    )
  ))
  result <- audit_project(root)
  expect_equal(paths(result), "known.rds")
  expect_equal(sum(codes(result) == "shadowed_function"), 2L)
  expect_true("unsupported_call" %in% codes(result))
})

test_that("contexts, pipes, and changed working directories retain uncertainty", {
  placeholder <- if (getRversion() >= "4.2.0") {
    '"input.rds" |> readRDS(file = _)'
  } else {
    character()
  }
  root <- project(list(
    "main.R" = c(
      'f <- function() readRDS("deferred.rds")',
      'if (FALSE) saveRDS(x, "conditional.rds")',
      'quote(readRDS("quoted.rds"))',
      '"input.rds" |> readRDS()',
      placeholder,
      'setwd("elsewhere")',
      'readRDS("relative.rds")'
    )
  ))
  result <- audit_project(root)
  expect_equal(result$io[[1]]$context, list("function"))
  expect_equal(result$io[[2]]$context, list("conditional"))
  expect_equal(result$io[[3]]$context, list("quoted"))
  piped <- result$io[seq.int(4L, 4L + length(placeholder))]
  expect_identical(vapply(piped, function(io) io$path$anchored_path, ""),
                   rep(file.path(root, "input.rds"), length(piped)))
  expect_null(result$io[[1]]$path$anchored_path)
  expect_equal(
    result$io[[2]]$path$anchored_path,
    file.path(root, "conditional.rds")
  )
  expect_equal(result$io[[2]]$path$candidates[[1]]$reachability, "inactive")
  expect_null(utils::tail(result$io, 1L)[[1]]$path$anchored_path)
})

test_that("source references are parsed without execution and cycles terminate", {
  root <- project(list(
    "main.R" = 'source("helper")',
    "missing.R" = 'source("missing")',
    "excluded.R" = 'source("skip/helper")',
    "helper" = c('source("main.R")', 'writeLines("executed", "SENTINEL")'),
    "skip/helper" = 'stop("excluded")'
  ))
  result <- audit_project(root, exclude = "skip")
  expect_equal(
    vapply(result$scripts, `[[`, "", "path"),
    c("excluded.R", "helper", "main.R", "missing.R")
  )
  expect_false(file.exists(file.path(root, "SENTINEL")))
  expect_true(all(
    c("source_not_available", "source_excluded") %in% codes(result)
  ))
})

test_that("long literal strings and raw strings are preserved", {
  value <- paste(rep("x", 1100L), collapse = "")
  root <- project(list(
    "main.R" = c(paste0('readRDS("', value, '")'), 'readRDS(r"(raw.rds)")')
  ))
  result <- audit_project(root)
  expect_equal(paths(result), c(value, "raw.rds"))
})

test_that("directory links do not escape the scan or recurse indefinitely", {
  skip_on_os("windows")
  root <- project(list("ok.R" = 'readRDS("x")'))
  outside <- project(list("foreign.R" = 'stop("outside")'))
  expect_true(file.symlink(outside, file.path(root, "external")))
  expect_true(file.symlink(root, file.path(root, "loop")))
  expect_true(file.symlink(
    file.path(outside, "foreign.R"),
    file.path(root, "alias.R")
  ))
  result <- audit_project(root)
  expect_equal(vapply(result$scripts, `[[`, "", "path"), c("alias.R", "ok.R"))
  expect_equal(result$scripts[[1]]$status, "not_followed")
  expect_true("symlink_not_followed" %in% codes(result))
})

test_that("empty reports have stable arrays and repeated inspection is deterministic", {
  root <- project()
  result <- audit_project(root)
  output <- tempfile(fileext = ".json")
  write_audit(result, output)
  json <- jsonlite::fromJSON(output, simplifyVector = FALSE)
  expect_identical(json$scripts, list())
  expect_identical(json$io, list())
  expect_identical(json$diagnostics, list())
  expect_identical(json$schema_version, "0.5.0")
  expect_identical(audit_project(root), result)
  expect_error(audit_project(root, include = "../outside.R"), "root-relative")
})

test_that("a damaged source is reported rather than silently truncated", {
  root <- project(list("ok.R" = 'readRDS("ok.rds")'))
  writeBin(
    c(charToRaw('readRDS("before")'), as.raw(0), charToRaw('readRDS("after")')),
    file.path(root, "damaged.R")
  )
  result <- audit_project(root)
  expect_equal(result$scripts[[1]]$status, "read_error")
  expect_equal(paths(result), "ok.rds")
  expect_true("file_unreadable" %in% codes(result))
})

test_that("magrittr pipelines propagate paths through static IO calls", {
  root <- project(list("main.R" = c(
    '"a.rds" %>% readRDS()',
    '"b.rds" %>% readRDS(file = .)',
    '"c.rds" %>% readRDS',
    '"d" %>% paste0(".rds") %>% base::readRDS()',
    'readRDS("e.rds") %>% saveRDS(file = "f.rds")',
    'readRDS("g" %>% paste0(".rds"))',
    '"h.rds" %>% base::readRDS',
    '"i" %>% readRDS(paste0(".", .))'
  )))
  result <- audit_project(root)
  expect_equal(sort(unlist(lapply(result$io, function(io) {
    if (!is.null(io$path$anchored_path)) basename(io$path$anchored_path)
  }))), paste0(letters[1:8], ".rds"))
  expect_equal(sum(vapply(result$io, function(io) io$operation == "write", FALSE)), 1L)
  expect_identical(utils::tail(result$io, 1L)[[1L]]$path$reason, "pipe_unsupported")
})
