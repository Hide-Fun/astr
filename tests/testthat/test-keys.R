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
