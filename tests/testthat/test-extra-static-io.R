test_that("optional APIs resolve paths without loading their packages", {
  lines <- c(
    'data.table::fread("source.csv")',
    'data.table::fread(file = "source with spaces.csv")',
    'data.table::fwrite(data, "table.csv", append = TRUE)',
    'arrow::read_parquet("in.parquet")',
    'arrow::write_feather(data, sink = "table.feather")',
    'arrow::write_csv_arrow(data, file = "arrow.csv")',
    'qs::qsave(data, "cache.qs")',
    'qs::qread("cache.qs")',
    'writexl::write_xlsx(data, "report.xlsx")',
    'openxlsx::loadWorkbook(xlsxFile = "template.xlsx")',
    'openxlsx::saveWorkbook(wb, "updated.xlsx")',
    'jsonlite::read_json("manifest.json")',
    'jsonlite::write_json(cfg, "options.json")'
  )
  root <- project(list("main.R" = lines))
  optional <- c("data.table", "arrow", "qs", "writexl", "openxlsx", "jsonlite")
  previously_loaded <- intersect(optional, loadedNamespaces())
  audit <- audit_project(root)
  expect_identical(intersect(optional, loadedNamespaces()), previously_loaded)
  expected <- c(
    "source.csv", "source with spaces.csv", "table.csv", "in.parquet",
    "table.feather", "arrow.csv", "cache.qs", "cache.qs", "report.xlsx",
    "template.xlsx", "updated.xlsx", "manifest.json", "options.json"
  )
  expect_identical(vapply(audit$io, function(x) x$path$anchored_path, ""), file.path(audit$root, expected))
  expect_identical(audit$io[[1L]]$operation, "read")
  expect_identical(audit$io[[3L]]$operation, "write")
})

test_that("fread command input and conflicting aliases never create file candidates", {
  root <- project(list("main.R" = c(
    'data.table::fread(cmd = "ls -l")',
    'data.table::fread("ls -l")',
    'data.table::fread(text = "x\\n1")',
    'arrow::write_csv_arrow(x, "one.csv", file = "two.csv")'
  )))
  audit <- audit_project(root)
  expect_true(all(lengths(lapply(audit$io, function(x) x$path$candidates)) == 0L))
  expect_identical(vapply(audit$io, function(x) x$path$reason, ""), c(
    "command_input_not_file", "file_or_command_unresolved",
    "literal_data_not_file", "argument_matching_unresolved"
  ))
})

test_that("ggsave combines directory and filename and fingerprints both inputs", {
  root <- project(list("main.R" = c(
    'dir <- "plots"',
    'ggplot2::ggsave("plot.pdf", p, NULL, dir)',
    'ggplot2::ggsave(filename = "number-%02d.png", path = dir)'
  )))
  audit <- audit_project(root)
  expect_identical(audit$io[[1L]]$resource, "plot")
  expect_identical(audit$io[[1L]]$path$anchored_path, file.path(audit$root, "plots/plot.pdf"))
  expect_identical(audit$io[[2L]]$path$resolution, "template")
  path <- file.path(root, "main.R")
  writeLines('ggplot2::ggsave(path = "figures", filename = "plot.pdf")', path)
  alternate <- audit_project(root)
  expect_false(identical(alternate$io[[1L]]$key, audit$io[[1L]]$key))
  writeLines('ggplot2::ggsave("plot.pdf", path = "figures")', path)
  expect_identical(audit_project(root)$io[[1L]]$key, alternate$io[[1L]]$key)
})

test_that("JSON observation targets preserve their registered path argument", {
  rules <- io_rules()
  reader <- rules[["jsonlite::read_json"]]
  writer <- rules[["jsonlite::write_json"]]
  expect_identical(reader$runtime_target, "jsonlite::read_json")
  expect_identical(writer$runtime_target, "jsonlite::write_json")
  expect_identical(reader$runtime_effect, "read")
  expect_identical(writer$runtime_effect, "replace")
  expect_true(all(vapply(list(reader, writer), function(rule) {
    rule$argument %in% names(formals(getExportedValue(rule$package, rule$name)))
  }, logical(1))))
})

test_that("additional single-path APIs register their observation effects", {
  effects <- c("data.table::fwrite" = "append_argument",
               "arrow::read_parquet" = "read", "arrow::write_parquet" = "replace",
               "qs::qread" = "read", "qs::qsave" = "replace",
               "writexl::write_xlsx" = "replace")
  rules <- io_rules()[names(effects)]
  expect_identical(vapply(rules, `[[`, "", "runtime_effect"), effects)
  expect_identical(unname(vapply(rules, `[[`, "", "runtime_target")), names(effects))
  for (rule in rules) {
    if (!requireNamespace(rule$package, quietly = TRUE)) next
    expect_true(rule$argument %in% names(formals(getExportedValue(rule$package, rule$name))))
  }
})
