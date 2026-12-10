test_that("astr_hash preserves order and hashes UTF-8 and raw bytes", {
  expected <- c(
    "900150983cd24fb0d6963f7d28e17f72",
    "d41d8cd98f00b204e9800998ecf8427e",
    "66ddcd97cfdeabb2f6fb8a999b4bc76f"
  )
  expect_identical(astr_hash(list("abc", raw(), "\u00e9")), expected)
  expect_identical(astr_hash(list(as.raw(c(0xc3, 0xa9)))), expected[[3L]])
  expect_identical(astr_hash(list()), character())
  path <- tempfile()
  writeBin(charToRaw("abc"), path)
  expect_identical(astr_hash(c(path, path), files = TRUE), rep(expected[[1L]], 2L))
  expect_identical(astr_hash(character(), files = TRUE), character())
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

test_that("native pipes retain the original call and argument locations", {
  skip_if(getRversion() < "4.2.0")
  source <- c(
    'readRDS("in.rds") |> saveRDS(file = "out.rds")',
    'readRDS("in.rds") |> f(y = _, z = readRDS("other.rds"))',
    'readRDS("in.rds") |> f(side |> g(z = _)) |> h()'
  )
  ast <- parse(text = source, keep.source = TRUE)
  data <- utils::getParseData(ast)
  children <- split(seq_len(nrow(data)), data$parent)
  indexed <- index_parse_ast(ast, data, function(id) children[[as.character(id)]])
  expr_ids <- as.character(data$id[data$token == "expr"])
  expect_true(all(vapply(expr_ids, exists, logical(1), envir = indexed, inherits = FALSE)))

  root <- project(list("main.R" = source))
  result <- audit_project(root)
  calls <- vapply(result$io, `[[`, "", "call")
  expect_true('saveRDS(file = "out.rds")' %in% calls)
  expect_true('readRDS("other.rds")' %in% calls)
  expect_length(result$io, 5L)
})

test_that("shorthand functions and member accesses preserve nested IO scopes", {
  root <- project(list("main.R" = paste0(
    "f <- ", intToUtf8(92L), '(x) readRDS("object.rds")$value'
  )))
  result <- audit_project(root)
  expect_identical(result$definitions[[1L]]$name, "f")
  expect_identical(result$io[[1L]]$context, list("function"))
  expect_identical(result$io[[1L]]$path$candidates[[1L]]$reachability, "deferred")
})

test_that("anonymous keys use scope-local ordinals and cannot collide with a named symbol", {
  root <- project(list("main.R" = c(
    'outer <- function() {',
    '  lapply(1, function(x) readRDS("out.rds"))',
    '  lapply(1, function(x) readRDS("out.rds"))',
    '  `<anonymous>` <- function(x) readRDS("out.rds")',
    '}'
  )))
  first <- audit_project(root)
  anonymous <- Filter(function(x) is.null(x$name), first$definitions)
  named <- Filter(function(x) identical(x$name, "<anonymous>"), first$definitions)[[1L]]
  expect_length(anonymous, 2L)
  expect_identical(anonymous[[1L]]$identity_group, anonymous[[2L]]$identity_group)
  expect_true(grepl("<anonymous>", anonymous[[1L]]$identity_group, fixed = TRUE))
  expect_false(identical(anonymous[[1L]]$identity_group, named$identity_group))
  expect_identical(vapply(anonymous, `[[`, "", "key"), vapply(seq_along(anonymous), function(i) {
    key_components(anonymous[[i]]$identity_group, i)
  }, ""))
  expect_length(unique(vapply(first$io, `[[`, "", "key")), 3L)
  path <- file.path(root, "main.R")
  writeLines(c("# shifted", readLines(path)), path)
  shifted <- audit_project(root)
  expect_identical(vapply(shifted$io, `[[`, "", "key"), vapply(first$io, `[[`, "", "key"))
  expect_identical(first$inputs$key_version, 2L)
  older <- first
  older$inputs$key_version <- 1L
  expect_identical(diff_audits(older, first)$reasons[[1L]]$field, "key_version")
})
