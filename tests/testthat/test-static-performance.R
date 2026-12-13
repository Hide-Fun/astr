test_that("source slices preserve parse text for diagnostics and I/O", {
  lines <- c(
    '  x <- mystery("a",',
    '               "\u00e9")',
    '\twriteLines("\u00e9",\tfile.path("out", "a"))',
    'readRDS("b"); readRDS("c")',
    paste0('readRDS("', strrep("s", 1300), '")')
  )
  source <- srcfilecopy("main.R", lines, isFile = FALSE)
  tree <- parse(text = lines, srcfile = source, keep.source = TRUE)
  parsed <- utils::getParseData(tree)
  calls <- c("mystery", "writeLines", "readRDS")
  tokens <- which(parsed$token == "SYMBOL_FUNCTION_CALL" & parsed$text %in% calls)
  ids <- parsed$parent[match(parsed$parent[tokens], parsed$id)]
  expected <- unname(utils::getParseText(parsed, ids))
  audit <- audit_project(project(list("main.R" = lines)))
  expect_identical(vapply(audit$io, `[[`, "", "call"), expected[-1L])
  expect_true(expected[[1L]] %in% vapply(audit$diagnostics, `[[`, "", "expression"))
})

test_that("a single audit keeps independent cycles and their internal evidence", {
  root <- project(list(
    "a.R" = c('readRDS("b")', 'saveRDS(0, "a")'),
    "b.R" = c('readRDS("a")', 'saveRDS(0, "b")'),
    "c.R" = c('readRDS("a")', 'readRDS("d")', 'saveRDS(0, "c")'),
    "d.R" = c('readRDS("c")', 'saveRDS(0, "d")')
  ))
  graph <- audit_project(root)$graph
  expect_identical(lapply(graph$cycles, `[[`, "scripts"),
                   list(list("a.R", "b.R"), list("c.R", "d.R")))
  expect_identical(lapply(graph$cycles, `[[`, "dependency_ids"),
                   list(list("dependency:1", "dependency:2"), list("dependency:4", "dependency:5")))
})
