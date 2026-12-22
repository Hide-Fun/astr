assert_index_matches <- function(root, ..., expected = NULL) {
  changed <- check_audit(root, changed = TRUE, ...)
  full <- check_audit(root, full = TRUE, ...)
  expect_identical(changed$warnings, full$warnings)
  expect_identical(changed$exit_code, full$exit_code)
  expect_identical(changed$changes, full$changes)
  if (!is.null(expected)) expect_identical(changed$exit_code, expected)
  changed
}

test_that("incremental checks account for both sides of a detached handoff and competing writers", {
  root <- project(list(
    "make.R" = 'saveRDS(1, "old.rds")',
    "use.R" = 'readRDS("old.rds")',
    "archive/old.R" = 'saveRDS(2, "./other.rds")',
    "separate.R" = 'saveRDS(3, "separate.rds")'
  ))
  initial <- index_audit(root)
  expect_identical(initial$status, "completed")
  expect_identical(initial$scripts, 4L)
  same <- assert_index_matches(root, expected = 0L)
  expect_length(same$meta$nondeterministic$index$recomputed, 0L)
  writeLines('saveRDS(1, "other.rds")', file.path(root, "make.R"))
  current <- assert_index_matches(root, expected = 1L)
  expect_identical(unlist(current$changes$scripts), "make.R")
  expect_setequal(unlist(current$meta$nondeterministic$index$recomputed), c("make.R", "use.R", "archive/old.R"))
  expect_identical(unname(cache_status(current)["make.R"]), "miss")
  expect_setequal(vapply(current$warnings, function(x) x$code, ""), c("multiple_writer_candidates", "missing_input"))
  again <- assert_index_matches(root, expected = 1L)
  expect_length(again$meta$nondeterministic$index$recomputed, 0L)
  writeLines('saveRDS(1, "old.rds")', file.path(root, "make.R"))
  reverted <- assert_index_matches(root, expected = 0L)
  expect_length(reverted$changes$scripts, 0L)
  expect_length(read_index(file.path(root, ".astr", "index"), "head")$data$selected, 0L)
})

test_that("additions, deletions, aliases and external file changes invalidate the index", {
  root <- project(list("a.R" = 'readRDS("x")', "b.R" = 'saveRDS(1,"y")'))
  index_audit(root)
  file.create(file.path(root, "x"))
  fresh <- assert_index_matches(root, expected = 0L)
  expect_true("x" %in% unlist(fresh$changes$paths))
  unlink(file.path(root, "x"))
  writeLines('saveRDS(1,"x")', file.path(root, "writer.R"))
  assert_index_matches(root, expected = 0L)
  file.rename(file.path(root, "writer.R"), file.path(root, "new.R"))
  assert_index_matches(root, expected = 0L)
  unlink(file.path(root, "new.R"))
  assert_index_matches(root, expected = 0L)
  if (.Platform$OS.type == "unix") {
    file.create(file.path(root, "y"))
    file.symlink("y", file.path(root, "x"))
    assert_index_matches(root, expected = 0L)
    writeLines('saveRDS(1,"x")', file.path(root, "new.R"))
    assert_index_matches(root, expected = 1L)
    unlink(file.path(root, "x"))
    assert_index_matches(root, expected = 0L)
  }
})

test_that("source joins and function duplicates survive partial updates", {
  root <- project(list(
    "main.R" = c('source("settings")', 'saveRDS(1, target)'),
    "settings" = 'target <- "free"',
    "writer.R" = 'saveRDS(2, "occupied")',
    "lib.R" = 'one <- function(x) x + 1',
    ".astr/policy.json" = '{"forbid_equivalence":["L1"]}'
  ))
  index_audit(root)
  writeLines('target <- "occupied"', file.path(root, "settings"))
  first <- assert_index_matches(root, expected = 1L)
  expect_true("multiple_writer_candidates" %in% vapply(first$warnings, function(x) x$code, ""))
  writeLines('two <- function(y) y + 1', file.path(root, "new.R"))
  second <- assert_index_matches(root, expected = 1L)
  expect_true("forbidden_equivalence" %in% vapply(second$warnings, function(x) x$code, ""))
  writeLines('saveRDS(1, "new")', file.path(root, "main.R"))
  assert_index_matches(root)
})

test_that("working changes drop obsolete neighbours and retain independent edits", {
  root <- project(list(
    "main.R" = 'saveRDS(1,"original")', "a.R" = 'saveRDS(1,"a")', "b.R" = 'saveRDS(1,"b")',
    "separate.R" = 'x <- 1', "input.R" = 'readRDS("input")', "input" = "exists"
  ))
  index_audit(root)
  modified <- function() {
    head <- read_index(file.path(root, ".astr", "index"), "head")$data
    index_strings(head$selected)
  }
  writeLines("x <- 2", file.path(root, "separate.R"))
  unlink(file.path(root, "input"))
  for (path in c("a", "b", "original")) {
    writeLines(sprintf('saveRDS(1,"%s")', path), file.path(root, "main.R"))
    first <- assert_index_matches(root, expected = 1L)
    again <- assert_index_matches(root, expected = 1L)
    expect_identical(first$warnings, again$warnings)
    expect_setequal(modified(), c("separate.R", "input.R",
                                 if (path != "original") c("main.R", paste0(path, ".R"))))
  }
  writeLines("x <- 1", file.path(root, "separate.R"))
  assert_index_matches(root, expected = 1L)
  expect_identical(modified(), "input.R")
})

test_that("the reference cannot be replaced by reading a damaged or incompatible snapshot", {
  root <- project(list("a.R" = 'readRDS("absent")'))
  expect_error(check_audit(root, changed = TRUE), "index")
  index_audit(root)
  expect_error(check_audit(root, changed = TRUE, max_expansions = 2), "index")
  writeLines('{"readonly":["data/"]}', file.path(root, ".astr", "policy.json"))
  expect_error(check_audit(root, changed = TRUE), "index")
  unlink(file.path(root, ".astr", "policy.json"))
  writeLines("corrupt", file.path(root, ".astr", "index", "base.jsonl"))
  expect_error(check_audit(root, changed = TRUE), "index")
  expect_identical(index_audit(root)$status, "completed")
  expect_identical(check_audit(root, changed = TRUE, fail_on = "any")$exit_code, 1L)
})

test_that("a report never replaces its task input or either index file", {
  root <- project(list("main.R" = 'saveRDS(1,"out")', ".astr/task.json" = '{"scripts":["main.R"]}'))
  directory <- file.path(root, ".astr", "custom")
  args <- c(root, "--index-dir", directory)
  base <- file.path(directory, "base.jsonl")
  expect_identical(astr_cli(c("index", args, "--output", base)), 2L)
  expect_false(file.exists(base))
  receipt <- index_audit(root, index_dir = directory)
  task <- file.path(root, ".astr", "task.json")
  original <- readLines(task)
  for (output in c(base, file.path(directory, "head.jsonl"), task)) {
    expect_identical(astr_cli(c("check", args, "--intent", task, "--output", output)), 2L)
  }
  if (.Platform$OS.type == "unix") {
    alias <- file.path(root, ".astr", "report.json")
    file.symlink(task, alias)
    expect_identical(astr_cli(c("check", args, "--intent", task, "--output", alias)), 2L)
  }
  expect_identical(readLines(task), original)
  expect_identical(read_index(directory)$checksum, receipt$snapshot)
})

test_that("an indexed warning retains the independent full scan's classification and ordering", {
  root <- project(list(
    "make.R" = c('readRDS("raw/x")', 'saveRDS(x, "out/y")'),
    "other.R" = 'saveRDS(x, "out/y")',
    "extra.R" = 'f <- function(x) x',
    ".astr/policy.json" = paste0(
      '{"owners":{"out/":["make.R"]},"readonly":["raw/"],',
      '"layers":{"a":["raw/"],"b":["out/"]},"allowed_flows":[],"entrypoints":["make.R"]}'
    )
  ))
  cache <- tempfile()
  directory <- tempfile()
  baseline <- baseline_audit(root)
  index_audit(root, index_dir = directory, cache = cache, jobs = 2L)
  edits <- list(
    c('readRDS("out/y")', 'saveRDS(1,"raw/x")', 'saveRDS(2,"raw/x")'),
    c('readRDS("out/y")', 'saveRDS(2,"raw/x")', 'saveRDS(2,"raw/x")'),
    'f <- function(x) 2',
    'source("make.R")',
    'saveRDS('
  )
  for (i in seq_along(edits)) {
    writeLines(edits[[i]], file.path(root, "extra.R"))
    changed <- assert_index_matches(root, baseline = baseline, index_dir = directory, cache = cache)
    plain <- check_audit(root, baseline, cache = NULL)
    expect_identical(changed$warnings, plain$warnings)
  }
  expect_false(dir.exists(file.path(root, ".astr", "index")))
  expect_error(index_audit(root, index_dir = file.path(root, "data")), "outside")
})

test_that("an indexed command is deterministic across fresh reads, damaged head and no-cache", {
  root <- project(list("a.R" = 'saveRDS(x, "result")', "b.R" = 'saveRDS(x, "other")'))
  args <- c(root, "--index-dir", file.path(root, ".astr", "custom"), "--jobs", "2")
  index <- capture.output(status <- astr_cli(c("index", args)))
  expect_identical(status, 0L)
  receipt <- jsonlite::fromJSON(paste(index, collapse = "\n"), simplifyVector = FALSE)
  expect_identical(receipt$snapshot, index_audit(root)$snapshot)
  writeLines('saveRDS(x, "result")', file.path(root, "b.R"))
  execute <- function(flags) {
    output <- capture.output(status <- astr_cli(c("check", args, flags)))
    expect_identical(status, 1L)
    result <- jsonlite::fromJSON(paste(output, collapse = "\n"), simplifyVector = FALSE)
    result$meta <- NULL
    result
  }
  first <- execute("--changed")
  expect_identical(execute("--changed"), first)
  writeLines("damaged", file.path(root, ".astr", "custom", "head.jsonl"))
  expect_identical(execute("--changed"), first)
  expect_identical(execute(c("--changed", "--no-cache")), first)
  expect_identical(execute("--full"), first)
  expect_identical(astr_cli(c("check", args, "--full", "--changed")), 2L)
})
