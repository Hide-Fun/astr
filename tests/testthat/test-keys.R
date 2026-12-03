test_that("astr_hash preserves order and hashes UTF-8 and raw bytes", {
  expected <- c(
    "900150983cd24fb0d6963f7d28e17f72",
    "d41d8cd98f00b204e9800998ecf8427e",
    "66ddcd97cfdeabb2f6fb8a999b4bc76f"
  )
  expect_identical(astr_hash(list("abc", raw(), "\u00e9")), expected)
  expect_identical(astr_hash(list(as.raw(c(0xc3, 0xa9)))), expected[[3L]])
  expect_identical(astr_hash(list()), character())
})

test_that("AST indexing preserves defaults, named arguments and rightward assignments", {
  source <- c(
    'out = function(p = readRDS("default.rds"), required) {',
    '  "body.rds" -> path',
    '  for (i in 1:2) base::readRDS(file = path)',
    '}'
  )
  ast <- parse(text = source, keep.source = TRUE)
  data <- utils::getParseData(ast, includeText = FALSE)
  children <- split(seq_len(nrow(data)), data$parent)
  indexed <- index_parse_ast(ast, data, function(id) children[[as.character(id)]])
  rows <- which(data$token %in% c("expr", "expr_or_assign_or_help"))

  expect_true(all(vapply(as.character(data$id[rows]), exists, logical(1),
    envir = indexed, inherits = FALSE
  )))
  for (row in rows) {
    id <- data$id[[row]]
    cached <- get(as.character(id), indexed, inherits = FALSE)[[1L]]
    reparsed <- parse(text = utils::getParseText(data, id), keep.source = FALSE)[[1L]]
    expect_identical(deparse(cached), deparse(reparsed))
  }
})

test_that("static identities survive line shifts and canonical IO argument names", {
  root <- project(list("main.R" = c(
    'f <- function(x = 1) saveRDS(x, "one.rds")',
    'f <- function(x) lapply(x, function(y) saveRDS(y, "two.rds"))'
  )))
  before <- audit_project(root)
  writeLines(c(
    "# shift the source locations",
    'f <- function(x = 1) saveRDS(file = "one.rds", object = x)',
    'f <- function(x) lapply(x, function(y) saveRDS(y, "two.rds"))'
  ), file.path(root, "main.R"))
  after <- audit_project(root)
  for (field in c("key", "content_hash")) {
    expect_identical(lapply(before$io, `[[`, field), lapply(after$io, `[[`, field))
    expect_identical(
      lapply(before$definitions, `[[`, field),
      lapply(after$definitions, `[[`, field)
    )
  }
  expect_length(unique(lapply(after$definitions, `[[`, "key")), 3L)
  expect_identical(script_key("cafe\u0301.R"), script_key("caf\u00e9.R"))

  writeLines('f <- function(x = 2) saveRDS(x, "other.rds")', file.path(root, "main.R"))
  changed <- audit_project(root)
  expect_identical(before$definitions[[1L]]$key, changed$definitions[[1L]]$key)
  expect_false(identical(
    before$definitions[[1L]]$content_hash, changed$definitions[[1L]]$content_hash
  ))
  expect_false(identical(before$io[[1L]]$key, changed$io[[1L]]$key))
})

test_that("audit identities are independent of script enumeration order", {
  root <- project(list(
    "b.R" = 'readRDS("data.rds")',
    "a.R" = 'saveRDS(1, "data.rds")'
  ))
  expected <- audit_project(root)
  scan <- scan_project
  testthat::local_mocked_bindings(scan_project = function(...) {
    inventory <- scan(...)
    inventory$scripts <- rev(inventory$scripts)
    inventory
  })
  reordered <- audit_project(root)
  expected$meta$nondeterministic <- NULL
  reordered$meta$nondeterministic <- NULL
  expect_identical(key_components(expected), key_components(reordered))
  expect_identical(expected$inputs$sources, lapply(expected$scripts, function(x) {
    x[c("key", "md5")]
  }))
})
