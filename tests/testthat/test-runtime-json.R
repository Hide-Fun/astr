snapshot_fixture <- function() {
  list(
    schema_version = "0.4.2",
    status = "partial",
    graph = list(
      files = list(list(path = "入力/測定.csv", size = 1.2345678901234567))
    ),
    io = list(),
    findings = list(),
    runtime = list(
      runs = list(list(id = "run-0001", status = "pending", message = NULL)),
      operations = lapply(seq_len(600L), function(i) {
        list(
          id = paste0("operation:", i),
          path = "入力/引用\"と\\改行\n.csv",
          values = c(NA_real_, Inf, -Inf, 1.2345678901234567),
          nullable = NULL,
          empty = list()
        )
      }),
      versions = list(list(
        id = "version:1",
        status = "incomplete",
        overlaps = list()
      )),
      dependencies = list(list(
        operation_id = "operation:1",
        candidates = list("version:1")
      ))
    ),
    summary = list(operations = 600L)
  )
}

snapshot_reference <- function(value) {
  paste(capture.output(write_audit(value)), collapse = "\n")
}

test_that("cached snapshots preserve complete JSON through appends, edits and removals", {
  value <- snapshot_fixture()
  cache <- new.env(parent = emptyenv())
  check <- function() {
    expect_identical(
      paste(astr:::runtime_json_fragments(value, cache), collapse = ""),
      snapshot_reference(value)
    )
  }
  check()
  value$runtime$runs[[1L]]$status <- "running"
  check()
  value$runtime$operations[[601L]] <- list(
    id = "operation:601",
    path = "new.csv"
  )
  check()
  value$runtime$operations[[1L]]$path <- "changed.csv"
  value$runtime$versions[[1L]]$overlaps <- list("operation:601")
  value$runtime$dependencies[[1L]]$candidates <- list("version:1", "version:2")
  check()
  value$runtime$operations <- value$runtime$operations[seq_len(512L)]
  check()
  value$runtime$operations <- list()
  value$runtime$runs[[1L]]$status <- "failed"
  value$runtime$runs[[1L]]$message <- "error\nwith \"quotes\" and 日本語"
  check()
  value[['extra"\nfield']] <- list(NULL, FALSE, 3L, list(nested = "value"))
  value <- value[rev(names(value))]
  check()
  value["runtime"] <- list(NULL)
  check()
  value$runtime <- list(operations = list(list(id = "replacement")))
  value$graph <- NULL
  check()
  value$runtime <- value$runtime$operations
  check()
  value$runtime <- list(operations = value$runtime)
  check()
})

test_that("status changes and history appends do not re-encode unaffected records", {
  value <- snapshot_fixture()
  cache <- new.env(parent = emptyenv())
  original <- yyjsonr::write_json_str
  encoded <- list()
  local_mocked_bindings(
    write_json_str = function(x, ...) {
      encoded[[length(encoded) + 1L]] <<- x
      original(x, ...)
    },
    .package = "yyjsonr"
  )
  operation_ids <- function(values) {
    ids <- character()
    visit <- function(x) {
      if (!is.list(x)) {
        return(invisible(NULL))
      }
      if (is.character(x$id) && startsWith(x$id, "operation:")) {
        ids <<- c(ids, x$id)
      }
      for (item in x) {
        visit(item)
      }
    }
    visit(values)
    ids
  }
  astr:::runtime_json_fragments(value, cache)
  encoded <- list()
  astr:::runtime_json_fragments(value, cache)
  expect_length(encoded, 0L)
  value$runtime$runs[[1L]]$status <- "running"
  astr:::runtime_json_fragments(value, cache)
  expect_length(encoded, 1L)
  expect_length(operation_ids(encoded), 0L)
  encoded <- list()
  value$runtime$operations[[601L]] <- list(
    id = "operation:601",
    path = "new.csv"
  )
  astr:::runtime_json_fragments(value, cache)
  ids <- operation_ids(encoded)
  expect_true("operation:601" %in% ids)
  expect_false("operation:1" %in% ids)
  expect_lt(length(ids), length(value$runtime$operations))
  encoded <- list()
  value$runtime$operations[[1L]]$path <- "changed.csv"
  astr:::runtime_json_fragments(value, cache)
  ids <- operation_ids(encoded)
  expect_true("operation:1" %in% ids)
  expect_false("operation:601" %in% ids)
})

test_that("cached snapshot writes retain the previous file if conversion fails", {
  output <- project()
  cache <- new.env(parent = emptyenv())
  value <- snapshot_fixture()
  astr:::write_runtime_snapshot(value, output, cache)
  path <- file.path(output, "audit.json")
  before <- readLines(path, warn = FALSE, encoding = "UTF-8")
  expect_identical(paste(before, collapse = "\n"), snapshot_reference(value))
  original <- yyjsonr::write_json_str
  local_mocked_bindings(
    write_json_str = function(x, ...) {
      if ("conversion failure" %in% unlist(x, use.names = FALSE)) {
        stop("planned conversion failure")
      }
      original(x, ...)
    },
    .package = "yyjsonr"
  )
  value$runtime$unsupported <- "conversion failure"
  expect_error(
    astr:::write_runtime_snapshot(value, output, cache),
    "planned conversion failure"
  )
  expect_identical(readLines(path, warn = FALSE, encoding = "UTF-8"), before)
  value$runtime$unsupported <- NULL
  value$status <- "completed"
  astr:::write_runtime_snapshot(value, output, cache)
  expect_identical(
    paste(readLines(path, warn = FALSE, encoding = "UTF-8"), collapse = "\n"),
    snapshot_reference(value)
  )
})
