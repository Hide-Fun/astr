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
  expect_identical(vapply(deletions, `[[`, "", "effect"), c("delete", "unknown", "delete"))
  versions <- Filter(function(x) x$kind == "delete", result$runtime$versions)
  expect_length(versions, 2L)
  expect_false(versions[[1L]]$state$exists)
  expect_identical(result$runtime$dependencies[[1L]]$candidate_version_ids, list(versions[[1L]]$id))
})

test_that("filesystem enumeration records search scope without reading results", {
  runtime_macos()
  root <- project(list(
    "main.R" = c(
      'hits <- 0L',
      'stopifnot(identical(list.files({ hits <- hits + 1L; "data" }), "item.txt"))',
      'stopifnot("data" %in% base::dir())',
      'stopifnot(identical(Sys.glob("data/*.txt"), "data/item.txt"), hits == 1L)'
    ),
    "data/item.txt" = "contents"
  ))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  searches <- Filter(function(op) op$effect == "search" && op$path$scope == "workspace",
                     audit$runtime$operations)
  expect_identical(vapply(searches, function(op) op$path$value, ""), c("data", ".", "data/*.txt"))
  expect_false(any(vapply(searches, `[[`, FALSE, "counts_as_access")))
  paths <- vapply(audit$runtime$files, `[[`, "", "logical_path")
  expect_false(any(grepl("/data(/|$)", paths)))
})

test_that("unlink records confirmed members of a vector after partial failure", {
  runtime_macos()
  root <- project(list("main.R" = c(
    'saveRDS(1, "first.rds")',
    'saveRDS(2, "second.rds")',
    'dir.create("keep")',
    'status <- suppressWarnings(unlink(c("first.rds", "keep", "second.rds", "first.rds")))',
    'stopifnot(status != 0L, dir.exists("keep"), !any(file.exists("first.rds", "second.rds")))'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  deletions <- Filter(function(op) op$effect == "delete", audit$runtime$operations)
  expect_identical(vapply(deletions, function(op) op$path$value, ""), c("first.rds", "second.rds"))
  expect_length(unique(vapply(deletions, `[[`, "", "internal_to")), 1L)
  versions <- Filter(function(version) version$kind == "delete", audit$runtime$versions)
  expect_identical(vapply(versions, `[[`, "", "operation_id"), vapply(deletions, `[[`, "", "id"))
})

test_that("successful copies and renames update file versions independently of failed members", {
  runtime_macos()
  root <- project(list("main.R" = c(
    'saveRDS(7, "source.rds")',
    'dir.create("archive")',
    'stopifnot(identical(file.copy(c("source.rds", "missing.rds"), "archive"), c(TRUE, FALSE)))',
    'stopifnot(file.rename("archive/source.rds", "moved.rds"))',
    'stopifnot(readRDS("moved.rds") == 7, !file.exists("archive/source.rds"))'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  members <- Filter(function(op) !is.null(op$internal_to) &&
    op$rule %in% c("base::file.copy", "base::file.rename"), audit$runtime$operations)
  expect_identical(vapply(members, `[[`, "", "effect"), c("read", "replace", "read", "replace", "delete"))
  expect_identical(vapply(members, function(op) basename(op$path$value), ""),
                   c("source.rds", "source.rds", "source.rds", "moved.rds", "source.rds"))
  changes <- Filter(function(version) version$kind %in% c("replace", "delete") &&
    version$operation_id %in% vapply(members, `[[`, "", "id"), audit$runtime$versions)
  expect_identical(vapply(changes, `[[`, "", "kind"), c("replace", "replace", "delete"))
})

test_that("recursive unlink observes removed files without following directory symlinks", {
  runtime_macos()
  root <- project(list(
    "main.R" = c(
      'stopifnot(file.symlink("../retained", "tree/link"))',
      'stopifnot(unlink("tree", recursive = TRUE) == 0L)',
      'stopifnot(!dir.exists("tree"), file.exists("retained/keep.txt"))'
    ),
    "tree/.hidden" = "hidden",
    "tree/sub/item.txt" = "contents",
    "retained/keep.txt" = "retained"
  ))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  deletions <- Filter(function(op) op$effect == "delete", audit$runtime$operations)
  expect_setequal(vapply(deletions, function(op) basename(op$path$value), ""),
                  c(".hidden", "item.txt"))
})

test_that("unlink observes glob matches and literal patterns independently", {
  runtime_macos()
  root <- project(list(
    "main.R" = c(
      'stopifnot(unlink("*.tmp", expand = FALSE) == 0L)',
      'stopifnot(file.exists("a.tmp"), !file.exists("*.tmp"))',
      'stopifnot(unlink("*.tmp") == 0L, !file.exists("a.tmp"), file.exists("keep.txt"))'
    ),
    "*.tmp" = "literal",
    "a.tmp" = "glob match",
    "keep.txt" = "retained"
  ))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  deletions <- Filter(function(op) op$effect == "delete", audit$runtime$operations)
  expect_identical(vapply(deletions, function(op) basename(op$path$value), ""), c("*.tmp", "a.tmp"))
})

test_that("directory copies and renames track confirmed regular-file members", {
  runtime_macos()
  root <- project(list(
    "main.R" = c(
      'dir.create("copies")',
      'stopifnot(file.copy("tree", "copies", recursive = TRUE))',
      'stopifnot(file.rename("copies/tree", "moved"))',
      'stopifnot(file.exists("tree/sub/item.txt", "moved/sub/item.txt"), !dir.exists("copies/tree"))'
    ),
    "tree/sub/item.txt" = "contents"
  ))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  members <- Filter(function(op) !is.null(op$internal_to) &&
    op$rule %in% c("base::file.copy", "base::file.rename"), audit$runtime$operations)
  expect_identical(vapply(members, `[[`, "", "effect"), c("read", "replace", "read", "replace", "delete"))
  expect_identical(vapply(members, function(op) substring(op$path$value, nchar(audit$runtime$workspace) + 2L), ""),
    c("tree/sub/item.txt", "copies/tree/sub/item.txt", "copies/tree/sub/item.txt",
      "moved/sub/item.txt", "copies/tree/sub/item.txt"))
})

test_that("transfer calls retain evaluated arguments when no file is written", {
  runtime_macos()
  root <- project(list("main.R" = c(
    'stopifnot(!file.copy("absent.rds", "unused.rds"))',
    'try(file.copy("absent.rds", stop("destination unavailable")), silent = TRUE)'
  )))
  audit <- execute_fixture(root)
  calls <- Filter(function(op) op$operation == "copy", audit$runtime$operations)
  expect_identical(vapply(calls, `[[`, "", "status"), c("returned", "failed"))
  expect_identical(vapply(calls[[1L]]$transfer_paths$from, `[[`, "", "value"), "absent.rds")
  expect_identical(vapply(calls[[1L]]$transfer_paths$to, `[[`, "", "value"), "unused.rds")
  expect_length(calls[[2L]]$transfer_paths$to, 0L)
  expect_false(any(vapply(audit$runtime$versions, function(v) identical(v$kind, "replace"), FALSE)))
})
