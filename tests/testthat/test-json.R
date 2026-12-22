test_that("agent reports use the same JSON serialization from the CLI and R", {
  root <- project(list("main.R" = 'saveRDS(1, "out")'))
  receipt <- index_audit(root)
  expect_identical(capture.output(write_audit(receipt)),
                   capture.output(status <- astr_cli(c("index", root))))
  expect_identical(status, 0L)
  focus <- focus_audit("path:out", root)
  expect_identical(capture.output(write_audit(focus)),
                   capture.output(status <- astr_cli(c("context", "path:out", "--root", root))))
  expect_identical(status, 0L)
  for (compact in c(FALSE, TRUE)) {
    report <- check_audit(root, changed = TRUE, compact = compact)
    args <- c("check", root, "--changed", if (compact) c("--format", "compact"))
    expect_identical(capture.output(write_audit(report)), capture.output(status <- astr_cli(args)))
    expect_identical(status, 0L)
  }
  expect_error(write_audit(list(schema_version = "1.0.0", type = "unknown")), "supported")
})

test_that("document serialization preserves audit objects, arrays, nulls and text", {
  value <- list(
    schema_version = "0.4.2",
    empty = list(),
    named_empty = structure(list(), names = character()),
    absent = NULL,
    empty_vectors = list(character(), integer(), logical(), numeric()),
    scalar = "one",
    one_item_array = list("one"),
    null_item_array = list(NULL),
    records = list(list(id = "io:1", count = 1L, observed = TRUE, path = NULL)),
    text = c(
      "入力/測定 α.txt",
      "a\"b\\c\n\t\r",
      "<script>\u2028\u2029",
      NA_character_
    ),
    missing = list(NA_real_, NaN, Inf, -Inf, NA_integer_, NA_character_, NA)
  )
  path <- tempfile(fileext = ".json")
  expect_invisible(astr:::write_json_document(value, path))
  parsed <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  reference <- jsonlite::fromJSON(
    jsonlite::toJSON(
      value,
      auto_unbox = TRUE,
      null = "null",
      na = "null",
      digits = NA
    ),
    simplifyVector = FALSE
  )
  expect_equal(parsed, reference)
  expect_identical(parsed$empty, list())
  expect_null(parsed$absent)
  expect_identical(parsed$one_item_array, list("one"))
  expect_identical(parsed$null_item_array, list(NULL))
  expect_identical(parsed$missing, rep(list(NULL), 7L))
  expect_match(paste(readLines(path), collapse = "\n"), '"named_empty": \\{\\}')
  stdout <- capture.output(astr:::write_json_document(value, ""))
  expect_equal(
    jsonlite::fromJSON(paste(stdout, collapse = "\n"), simplifyVector = FALSE),
    parsed
  )
})

test_that("document serialization retains finite double precision without rounding", {
  numbers <- c(
    0.1,
    pi,
    1 / 3,
    1e-300,
    1.2345678901234567,
    1788506011.10269,
    2^53 - 1,
    .Machine$double.xmin,
    .Machine$double.xmax
  )
  path <- tempfile(fileext = ".json")
  astr:::write_json_document(list(numbers = numbers), path)
  parsed <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  expect_identical(unlist(parsed$numbers, use.names = FALSE), numbers)
})
