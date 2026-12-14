test_that("unresolved path origins remain visible without suppressing intent checks", {
  root <- project(list("a.R" = c(
    'dir <- tempfile()',
    'tmp <- file.path(dir, "x")',
    'saveRDS(1, tmp)',
    'saveRDS(1, file.path("results", name))',
    'readRDS(Sys.getenv("INPUT"))',
    'file.copy(tmp, file.path("results", name))',
    'unlink(opaque())'
  )))
  index_audit(root)
  report <- audit_project(root)
  classes <- vapply(report$io, function(x) x$classification$category, "")
  expect_identical(unname(classes), c("temporary", "persistent_candidate",
                                     "runtime_dependent", "mixed", "unknown"))
  info <- focus_audit("script:a.R", root)
  expect_equal(sum(unlist(info$coverage$categories)), 5L)
  expect_equal(info$coverage$categories$temporary, 1L)
  check <- check_audit(root, changed = TRUE, compact = TRUE,
                      intent = list(scripts = "a.R", expected_outputs = "expected.rds"))
  expect_identical(check$exit_code, 0L)
  expect_gt(check$totals$undetermined, 0L)
  expect_equal(check$totals$unresolved, 5L)
  expect_setequal(vapply(check$unresolved, function(x) x$classification$category, ""), classes)
  output <- tempfile()
  expect_identical(astr_cli(c("unresolved", root, "--target", "a.R", "--output", output)), 0L)
  expect_equal(jsonlite::fromJSON(output, simplifyVector = FALSE)$categories, info$coverage$categories)
})

test_that("temporary provenance respects lexical scope, branches and custom directories", {
  root <- project(list("a.R" = c(
    'dir <- tempfile()',
    'inner <- function(dir) readRDS(file.path(dir, "x"))',
    'if (condition) dest <- tempfile()',
    'saveRDS(1, dest)',
    'saveRDS(1, tempfile(tmpdir = "results"))',
    'saveRDS(1, file.path(dir, "..", "escape"))',
    'saveRDS(1, tempfile(tmpdir = tempdir()))'
  )))
  rows <- audit_project(root)$io
  expect_identical(rows[[1L]]$classification$category, "runtime_dependent")
  for (i in 2:4) expect_false(identical(rows[[i]]$classification$category, "temporary"))
  expect_identical(rows[[5L]]$classification$category, "temporary")
})

test_that("entry caches reproduce full facts after edits to callers and shared sources", {
  entry <- 'script <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[[1]]))'
  caller <- function(name) c(entry, 'source(file.path(dirname(script), "lib.R"))',
                             sprintf('emit(dirname(script), "%s")', name))
  root <- project(list("a.R" = caller("a"), "b.R" = caller("b"),
                       "lib.R" = 'emit <- function(dir, file) saveRDS(1, file.path(dir, file))'))
  index_audit(root)
  for (edit in list(list("a.R", caller("b")),
                    list("lib.R", 'emit <- function(dir, file) saveRDS(1, file.path(dir, "new", file))'))) {
    writeLines(edit[[2L]], file.path(root, edit[[1L]]))
    changed <- check_audit(root, changed = TRUE)
    full <- check_audit(root, full = TRUE, cache = NULL)
    changed$meta <- full$meta <- NULL
    expect_identical(changed, full)
    fresh <- static_facts(static_session(root))
    warm <- static_facts(static_session(root, cache = file.path(root, ".astr", "cache")))
    expect_identical(warm$io, fresh$io)
    expect_identical(warm$inference, fresh$inference)
  }
})
