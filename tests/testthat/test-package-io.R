test_that("optional I/O rules resolve paths without loading their packages", {
  loaded <- loadedNamespaces()
  root <- project(list(
    "main.R" = c(
      'readr::read_csv("input.csv", show_col_types = FALSE)',
      'readr::write_excel_csv(x, "output.csv", append = TRUE)',
      'readxl::read_excel(sheet = "data", path = "input.xlsx")',
      'readxl::read_xls("legacy.xls")',
      'readxl::read_xlsx("modern.xlsx")',
      'ragg::agg_png("figure.png")',
      'grDevices::cairo_pdf("figure.pdf")',
      'sink("report.txt")'
    )
  ))
  result <- audit_project(root)
  expect_setequal(loadedNamespaces(), loaded)
  expect_equal(
    paths(result),
    c(
      "input.csv",
      "output.csv",
      "input.xlsx",
      "legacy.xls",
      "modern.xlsx",
      "figure.png",
      "figure.pdf",
      "report.txt"
    )
  )
  expect_equal(
    vapply(result$io, `[[`, "", "operation"),
    c("read", "write", "read", "read", "read", "write", "write", "write")
  )
  literal <- audit_project(project(list(
    "main.R" = 'readr::read_csv("value\\n1")'
  )))
  expect_equal(literal$io[[1L]]$path$reason, "literal_data_not_file")
  expect_length(literal$graph$files, 0L)
})

test_that("late readr loading preserves promises, append, aliases, and failed reads", {
  runtime_macos()
  skip_if_not_installed("readr")
  root <- project(list(
    "main.R" = c(
      'stopifnot(!"readr" %in% loadedNamespaces(), !"readxl" %in% loadedNamespaces())',
      'hits <- 0L',
      'readr::write_csv(data.frame(value = 1), {hits <- hits + 1L; "table.csv"})',
      'library(readr)',
      'writer <- write_csv',
      'writer(data.frame(value = 2), "table.csv", append = TRUE)',
      'x <- read_csv({hits <- hits + 1L; "table.csv"}, show_col_types = FALSE)',
      'stopifnot(hits == 2L, identical(x$value, c(1, 2)))',
      'readr::write_rds(x, "table.rds")',
      'stopifnot(isTRUE(all.equal(readr::read_rds("table.rds"), x)))',
      'try(readr::read_csv("missing.csv", show_col_types = FALSE), silent = TRUE)',
      'try(readr::write_delim(NULL, stop("path must not be forced")), silent = TRUE)',
      'readr::write_lines("ok", "lines.txt")',
      'stopifnot(readr::read_lines("lines.txt") == "ok")',
      'invisible(readr::read_csv(I(paste0("private-", "inline\\n1")), show_col_types = FALSE))'
    )
  ))
  result <- execute_fixture(root)
  expect_equal(
    result$runtime$runs[[1L]]$status,
    "succeeded",
    info = result$runtime$runs[[1L]]$reason
  )
  expect_length(result$runtime$issues, 0L)
  expect_equal(
    readLines(file.path(result$runtime$workspace, "table.csv")),
    c("value", "1", "2")
  )
  operations <- result$runtime$operations
  counted <- Filter(
    function(x) x$counts_as_access && startsWith(x$rule, "readr::"),
    operations
  )
  csv <- Filter(function(x) x$rule == "readr::write_csv", counted)
  expect_length(csv, 2L)
  expect_equal(vapply(csv, `[[`, "", "effect"), c("replace", "append"))
  child <- Filter(
    function(x) x$rule == "readr::write_delim" && !is.null(x$internal_to),
    operations
  )
  expect_length(child, 2L)
  expect_false(any(vapply(child, `[[`, TRUE, "counts_as_access")))
  failure <- Filter(
    function(x) x$rule == "readr::read_csv" && x$status == "failed",
    counted
  )[[1L]]
  expect_equal(failure$path$value, "missing.csv")
  not_forced <- Filter(
    function(x) x$rule == "readr::write_delim" && x$status == "failed",
    counted
  )[[1L]]
  expect_null(not_forced$path)
  expect_match(not_forced$message, "is.data.frame")
  literal <- Filter(
    function(x) identical(x$path$reason, "literal_data_not_file"),
    operations
  )
  expect_length(literal, 1L)
  expect_false(literal[[1L]]$counts_as_access)
  expect_false(grepl(
    "private-inline",
    paste(readLines(result$runtime$events_file), collapse = "\n"),
    fixed = TRUE
  ))
  expect_false(file.exists(file.path(root, "table.csv")))
})

test_that("readxl records workbook paths with sheets and range arguments", {
  runtime_macos()
  skip_if_not_installed("readxl")
  root <- project(list(
    "main.R" = c(
      'stopifnot(!"readxl" %in% loadedNamespaces())',
      'hits <- 0L',
      'x <- readxl::read_excel({hits <- hits + 1L; "input.xlsx"}, sheet = "mtcars")',
      'library(readxl)',
      'y <- read_xlsx("input.xlsx", range = "mtcars!A1:B4")',
      'z <- read_xls("input.xls", sheet = "mtcars", n_max = 3)',
      'stopifnot(hits == 1L, nrow(x) == 32L, nrow(y) == 3L, nrow(z) == 3L)',
      'try(read_excel("absent.xlsx"), silent = TRUE)'
    )
  ))
  expect_true(file.copy(
    system.file("extdata", "datasets.xlsx", package = "readxl"),
    file.path(root, "input.xlsx")
  ))
  expect_true(file.copy(
    system.file("extdata", "datasets.xls", package = "readxl"),
    file.path(root, "input.xls")
  ))
  result <- execute_fixture(root)
  expect_equal(
    result$runtime$runs[[1L]]$status,
    "succeeded",
    info = result$runtime$runs[[1L]]$reason
  )
  expect_length(result$runtime$issues, 0L)
  reads <- Filter(
    function(x) x$counts_as_access && startsWith(x$rule, "readxl::"),
    result$runtime$operations
  )
  expect_equal(
    vapply(reads, function(x) x$path$value, ""),
    c("input.xlsx", "input.xlsx", "input.xls", "absent.xlsx")
  )
  expect_equal(
    vapply(reads, `[[`, "", "status"),
    c("returned", "returned", "returned", "failed")
  )
})

test_that("sink records file destinations without counting closure or in-memory capture", {
  runtime_macos()
  root <- project(list(
    "main.R" = c(
      'hits <- 0L',
      'sink({hits <- hits + 1L; "report.txt"})',
      'cat("first\\n")',
      'sink()',
      'sink("report.txt", append = TRUE)',
      'cat("second\\n")',
      'sink(file = NULL)',
      'stopifnot(hits == 1L, identical(capture.output(cat("memory")), "memory"))',
      'try(sink("absent/failed.txt"), silent = TRUE)'
    )
  ))
  result <- execute_fixture(root)
  expect_equal(
    result$runtime$runs[[1L]]$status,
    "succeeded",
    info = result$runtime$runs[[1L]]$reason
  )
  expect_equal(
    readLines(file.path(result$runtime$workspace, "report.txt")),
    c("first", "second")
  )
  opens <- Filter(
    function(x) x$effect == "stream_open",
    result$runtime$operations
  )
  expect_length(opens, 3L)
  expect_false(any(vapply(opens, `[[`, TRUE, "counts_as_access")))
  expect_equal(
    vapply(opens, `[[`, "", "status"),
    c("returned", "returned", "failed")
  )
  expect_length(result$runtime$overwrites, 0L)
  data <- astr:::visualization_data(result)
  edges <- Filter(function(x) x$kind == "stream", data$network$edges)
  expect_length(edges, 2L)
  expect_true(all(vapply(edges, `[[`, TRUE, "uncertain")))
  expect_length(Filter(function(x) !x$resolved, data$network$nodes), 0L)
})

test_that("ggsave paths are observed through ragg and cairo devices", {
  runtime_macos()
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("ragg")
  skip_if_not(capabilities("cairo"))
  root <- project(list(
    "main.R" = c(
      'stopifnot(!"ragg" %in% loadedNamespaces())',
      'library(ggplot2)',
      'p <- ggplot(data.frame(x = 1:3, y = 1:3), aes(x, y)) + geom_point()',
      'ggsave("figure.png", p, path = "plots", device = ragg::agg_png, width = 2, height = 2)',
      'ggsave("figure.pdf", p, path = "plots", device = grDevices::cairo_pdf, width = 2, height = 2)'
    )
  ))
  dir.create(file.path(root, "plots"))
  result <- execute_fixture(root)
  expect_equal(
    result$runtime$runs[[1L]]$status,
    "succeeded",
    info = result$runtime$runs[[1L]]$reason
  )
  expect_length(result$runtime$issues, 0L)
  devices <- Filter(
    function(x) x$effect == "device_open",
    result$runtime$operations
  )
  expect_equal(
    vapply(devices, `[[`, "", "rule"),
    c("ragg::agg_png", "grDevices::cairo_pdf")
  )
  expect_equal(
    vapply(devices, function(x) x$path$value, ""),
    c("plots/figure.png", "plots/figure.pdf")
  )
  expect_false(any(vapply(devices, `[[`, TRUE, "counts_as_access")))
  saves <- Filter(function(op) op$rule == "ggplot2::ggsave", result$runtime$operations)
  expect_identical(vapply(saves, function(op) op$path$value, ""), c("plots/figure.png", "plots/figure.pdf"))
  expect_identical(vapply(saves, `[[`, "", "effect"), rep("replace", 2L))
  expect_identical(vapply(Filter(function(v) v$kind == "replace", result$runtime$versions),
                          `[[`, "", "operation_id"), vapply(saves, `[[`, "", "id"))

  expect_true(all(
    file.info(file.path(
      result$runtime$workspace,
      "plots",
      c("figure.png", "figure.pdf")
    ))$size >
      0
  ))
})

test_that("JSON API observation records writes, reads and failed reads", {
  runtime_macos()
  root <- project(list("main.R" = c(
    'hits <- 0L',
    'jsonlite::write_json(list(value = 1), { hits <- hits + 1L; "result.json" })',
    'jsonlite::read_json({ hits <- hits + 1L; "result.json" })',
    'stopifnot(hits == 2L)',
    'try(jsonlite::read_json("missing.json"), silent = TRUE)'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  operations <- Filter(function(op) startsWith(op$rule, "jsonlite::"), audit$runtime$operations)
  expect_identical(vapply(operations, `[[`, "", "effect"), c("replace", "read", "read"))
  expect_identical(vapply(operations, `[[`, "", "status"), c("returned", "returned", "failed"))
})

test_that("fwrite observes one lazy path and distinguishes append from replacement", {
  runtime_macos()
  skip_if_not_installed("data.table")
  root <- project(list("main.R" = c(
    'hits <- 0L',
    'data.table::fwrite(data.frame(x = 1L), { hits <- hits + 1L; "out.csv" })',
    'data.table::fwrite(data.frame(x = 2L), { hits <- hits + 1L; "out.csv" }, append = TRUE)',
    'stopifnot(hits == 2L, identical(readLines("out.csv"), c("x", "1", "2")))'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  writes <- Filter(function(op) op$rule == "data.table::fwrite", audit$runtime$operations)
  expect_identical(vapply(writes, `[[`, "", "effect"), c("replace", "append"))
  expect_identical(vapply(writes, `[[`, "", "status"), rep("returned", 2L))
})

test_that("openxlsx reads observe the forced file argument and preserve workbook inputs", {
  runtime_macos()
  skip_if_not_installed("openxlsx")
  root <- project(list("main.R" = c(
    'openxlsx::write.xlsx(data.frame(x = 7), "input.xlsx")',
    'hits <- 0L',
    'value <- openxlsx::read.xlsx(xlsxF = { hits <- hits + 1L; "input.xlsx" })',
    'workbook <- openxlsx::loadWorkbook("input.xlsx")',
    'stopifnot(value$x == 7, hits == 1L, openxlsx::read.xlsx(workbook)$x == 7)',
    'try(openxlsx::read.xlsx("missing.xlsx"), silent = TRUE)'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  reads <- Filter(function(op) op$rule == "openxlsx::read.xlsx", audit$runtime$operations)
  expect_identical(vapply(reads, `[[`, "", "status"), c("returned", "returned", "failed"))
  expect_identical(lapply(reads, function(op) op$path$value), list("input.xlsx", NULL, "missing.xlsx"))
})

test_that("loadWorkbook records the selected file without forcing the unused argument", {
  runtime_macos()
  skip_if_not_installed("openxlsx")
  root <- project(list("main.R" = c(
    'openxlsx::write.xlsx(data.frame(x = 7), "input.xlsx")',
    'first <- openxlsx::loadWorkbook(stop("unused"), xlsxFile = "input.xlsx")',
    'second <- openxlsx::loadWorkbook("input.xlsx", xlsxFile = NULL)',
    'utils::unzip("input.xlsx", exdir = "expanded")',
    'third <- openxlsx::loadWorkbook("expanded", xlsxFile = stop("unused"), isUnzipped = TRUE)',
    'stopifnot(all(vapply(list(first, second, third), inherits, FALSE, "Workbook")))'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  reads <- Filter(function(op) op$rule == "openxlsx::loadWorkbook", audit$runtime$operations)
  expect_identical(vapply(reads, function(op) op$path$value, ""), c("input.xlsx", "input.xlsx", "expanded"))
  expect_identical(lapply(reads, `[[`, "path_reason"), list(NULL, NULL, "expanded_workbook_directory"))
})

test_that("Arrow file APIs trace reads and writes with one counted access per call", {
  runtime_macos()
  skip_if_not_installed("arrow")
  root <- project(list(
    "main.R" = c(
      'x <- data.frame(x = 7L)',
      'arrow::write_feather(x, "feather.arrow")',
      'arrow::write_ipc_file(x, "file.arrow")',
      'arrow::write_ipc_stream(x, "stream.arrow")',
      'stopifnot(arrow::read_feather("feather.arrow")$x == 7L)',
      'stopifnot(arrow::read_ipc_file("file.arrow")$x == 7L)',
      'stopifnot(arrow::read_ipc_stream("stream.arrow")$x == 7L)',
      'stopifnot(arrow::read_csv_arrow("data.csv")$x == 7L)',
      'stopifnot(arrow::read_tsv_arrow("data.csv")$x == 7L)',
      'stopifnot(arrow::read_delim_arrow("data.csv", delim = "|")$x == 7L)',
      'stopifnot(arrow::read_json_arrow("data.jsonl")$x == 7L)'
    ),
    "data.csv" = c("x", "7"),
    "data.jsonl" = '{"x":7}'
  ))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  operations <- Filter(function(op) startsWith(op$rule, "arrow::") && op$counts_as_access,
                       audit$runtime$operations)
  expect_identical(vapply(operations, function(op) op$path$value, ""), c(
    "feather.arrow", "file.arrow", "stream.arrow", "feather.arrow", "file.arrow",
    "stream.arrow", rep("data.csv", 3L), "data.jsonl"
  ))
  expect_identical(vapply(operations, `[[`, "", "effect"), c(rep("replace", 3L), rep("read", 7L)))
})

test_that("Arrow CSV writes capture either destination argument without forcing a conflict", {
  runtime_macos()
  skip_if_not_installed("arrow")
  root <- project(list("main.R" = c(
    'x <- data.frame(x = 7L)',
    'hits <- 0L',
    'arrow::write_csv_arrow(x, sink = { hits <- hits + 1L; "sink.csv" })',
    'arrow::write_csv_arrow(x, file = { hits <- hits + 1L; "file.csv" })',
    'error <- tryCatch(arrow::write_csv_arrow(x, sink = stop("forced"), file = stop("forced")), error = conditionMessage)',
    'stopifnot(hits == 2L, file.exists("sink.csv", "file.csv"), !grepl("forced", error, fixed = TRUE))'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  writes <- Filter(function(op) op$rule == "arrow::write_csv_arrow", audit$runtime$operations)
  expect_identical(lapply(writes, function(op) op$path$value), list("sink.csv", "file.csv", NULL))
  expect_identical(vapply(writes, `[[`, "", "status"), c("returned", "returned", "failed"))
  expect_identical(sum(vapply(audit$runtime$versions, function(x) x$kind == "replace", FALSE)), 2L)
})

test_that("Arrow Dataset records scope without fabricating component file operations", {
  runtime_macos()
  skip_if_not_installed("arrow")
  root <- project(list("main.R" = c(
    'arrow::write_dataset(data.frame(x = 7L), "dataset")',
    'ds <- arrow::open_dataset("dataset")',
    'stopifnot(inherits(ds, "Dataset"), length(list.files("dataset")) == 1L)'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  operations <- Filter(function(op) op$effect == "dataset", audit$runtime$operations)
  expect_identical(vapply(operations, function(op) op$path$value, ""), rep("dataset", 2L))
  expect_identical(vapply(operations, `[[`, "", "operation"), c("write", "read"))
  expect_false(any(vapply(operations, `[[`, FALSE, "counts_as_access")))
  paths <- vapply(audit$runtime$files, `[[`, "", "logical_path")
  expect_false(any(grepl("/dataset(/|$)", paths)))
})

test_that("fread distinguishes file arguments from literal and ambiguous input", {
  runtime_macos()
  skip_if_not_installed("data.table")
  root <- project(list(
    "main.R" = c(
      'stopifnot(data.table::fread("data.csv")$x == 7L)',
      'hits <- 0L',
      'stopifnot(data.table::fread(file = { hits <- hits + 1L; "with space.csv" })$x == 7L)',
      'stopifnot(data.table::fread(text = "x\n7")$x == 7L)',
      'stopifnot(data.table::fread("x\n7")$x == 7L, hits == 1L)',
      'try(data.table::fread(cmd = stop("before command")), silent = TRUE)'
    ),
    "data.csv" = c("x", "7"),
    "with space.csv" = c("x", "7")
  ))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  reads <- Filter(function(op) op$rule == "data.table::fread", audit$runtime$operations)
  expect_identical(lapply(reads, function(op) op$path$value),
                   list("data.csv", "with space.csv", NULL, NULL, NULL))
  expect_identical(lapply(reads, `[[`, "path_reason"),
                   list(NULL, NULL, "literal_data_not_file", "file_or_command_unresolved", "command_input_not_file"))
})

test_that("openxlsx reports verified writes and preserves overwrite errors", {
  runtime_macos()
  skip_if_not_installed("openxlsx")
  root <- project(list("main.R" = c(
    'wb <- openxlsx::write.xlsx(data.frame(x = 7), "first.xlsx")',
    'stopifnot(isTRUE(openxlsx::saveWorkbook(wb, "second.xlsx", returnValue = TRUE)))',
    'try(openxlsx::saveWorkbook(wb, "second.xlsx"), silent = TRUE)',
    'stopifnot(openxlsx::read.xlsx("second.xlsx")$x == 7)'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  writes <- Filter(function(op) op$rule %in% c("openxlsx::write.xlsx", "openxlsx::saveWorkbook") &&
    is.null(op$internal_to), audit$runtime$operations)
  expect_identical(vapply(writes, `[[`, "", "effect"), c("replace", "replace", "unknown"))
  expect_identical(vapply(writes, `[[`, "", "status"), c("returned", "returned", "failed"))
  ids <- vapply(writes, `[[`, "", "id")
  expect_identical(sum(vapply(audit$runtime$versions, function(v) !is.null(v$operation_id) && v$operation_id %in% ids, FALSE)), 2L)
})

test_that("Parquet records replacement and reading of the generated version", {
  runtime_macos()
  skip_if_not_installed("arrow")
  root <- project(list("main.R" = c(
    'arrow::write_parquet(data.frame(value = 7L), "data.parquet")',
    'stopifnot(arrow::read_parquet("data.parquet")$value == 7L)',
    'try(arrow::read_parquet("missing.parquet"), silent = TRUE)'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  parquet <- Filter(function(op) op$rule %in% c("arrow::write_parquet", "arrow::read_parquet") &&
    op$counts_as_access, audit$runtime$operations)
  expect_identical(vapply(parquet, `[[`, "", "status"), c("returned", "returned", "failed"))
  write <- Filter(function(v) identical(v$operation_id, parquet[[1L]]$id), audit$runtime$versions)
  expect_identical(vapply(write, `[[`, "", "kind"), "replace")
  read <- Filter(function(edge) identical(edge$operation_id, parquet[[2L]]$id),
                 audit$runtime$dependencies)
  expect_identical(read[[1L]]$candidate_version_ids, list(write[[1L]]$id))
})

test_that("writexl records the requested workbook and a failed destination", {
  runtime_macos()
  skip_if_not_installed("writexl")
  root <- project(list("main.R" = c(
    'writexl::write_xlsx(data.frame(value = 7L), "out.xlsx")',
    'try(writexl::write_xlsx(data.frame(value = 8L), "missing/out.xlsx"), silent = TRUE)',
    'stopifnot(file.exists("out.xlsx"))'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  writes <- Filter(function(op) op$rule == "writexl::write_xlsx", audit$runtime$operations)
  expect_identical(vapply(writes, function(op) op$path$value, ""), c("out.xlsx", "missing/out.xlsx"))
  expect_identical(vapply(writes, `[[`, "", "status"), c("returned", "failed"))
})

test_that("qs reads the version produced by qsave", {
  platform <- Sys.info()[["sysname"]]
  skip_if(!platform %in% c("Darwin", "Linux"))
  if (platform == "Linux") skip_if(Sys.which("bwrap") == "" || Sys.which("python3") == "")
  skip_if_not_installed("qs")
  root <- project(list("main.R" = c(
    'qs::qsave(7L, "out.qs")',
    'stopifnot(qs::qread("out.qs") == 7L)'
  )))
  audit <- execute_fixture(root)
  expect_identical(audit$runtime$runs[[1L]]$status, "succeeded")
  operations <- Filter(function(op) startsWith(op$rule, "qs::") && op$counts_as_access,
                       audit$runtime$operations)
  expect_identical(vapply(operations, `[[`, "", "effect"), c("replace", "read"))
  written <- Filter(function(version) identical(version$operation_id, operations[[1L]]$id),
                    audit$runtime$versions)
  dependencies <- Filter(function(edge) identical(edge$operation_id, operations[[2L]]$id),
                         audit$runtime$dependencies)
  expect_identical(dependencies[[1L]]$candidate_version_ids, list(written[[1L]]$id))
})
