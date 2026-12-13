# Optional APIs are recorded as data so a static scan never loads their packages.
# These entries share the registry with the observer. Runtime targets can be
# enabled individually once their argument forcing and effects are covered.
extra_io_rules <- function() {
  table <- list(
    "base::list.files" = list("read", "path", c("path", "pattern", "all.files",
      "full.names", "recursive", "ignore.case", "include.dirs", "no..", "fixed")),
    "base::dir" = list("read", "path", c("path", "pattern", "all.files",
      "full.names", "recursive", "ignore.case", "include.dirs", "no..", "fixed")),
    "base::Sys.glob" = list("read", "paths", c("paths", "dirmark")),
    "base::unlink" = list("delete", "x", c("x", "recursive", "force", "expand")),
    "base::file.copy" = list("copy", "from", c("from", "to", "overwrite", "recursive",
      "copy.mode", "copy.date")),
    "base::file.rename" = list("move", "from", c("from", "to")),
    "data.table::fread" = list("read", "file", c("input", "file", "text", "cmd", "...")),
    "data.table::fwrite" = list("write", "file", c("x", "file", "append", "...")),
    "arrow::read_parquet" = list("read", "file", c("file", "...")),
    "arrow::read_feather" = list("read", "file", c("file", "...")),
    "arrow::read_ipc_file" = list("read", "file", c("file", "...")),
    "arrow::read_ipc_stream" = list("read", "file", c("file", "...")),
    "arrow::read_csv_arrow" = list("read", "file", c("file", "...")),
    "arrow::read_tsv_arrow" = list("read", "file", c("file", "...")),
    "arrow::read_delim_arrow" = list("read", "file", c("file", "delim", "...")),
    "arrow::read_json_arrow" = list("read", "file", c("file", "...")),
    "arrow::write_parquet" = list("write", "sink", c("x", "sink", "...")),
    "arrow::write_feather" = list("write", "sink", c("x", "sink", "...")),
    "arrow::write_ipc_file" = list("write", "sink", c("x", "sink", "...")),
    "arrow::write_ipc_stream" = list("write", "sink", c("x", "sink", "...")),
    "arrow::write_csv_arrow" = list("write", "sink", c("x", "sink", "file", "include_header", "col_names", "batch_size", "na", "write_options", "...")),
    "arrow::open_dataset" = list("read", "sources", c("sources", "...")),
    "arrow::write_dataset" = list("write", "path", c("dataset", "path", "...")),
    "qs::qread" = list("read", "file", c("file", "...")),
    "qs::qsave" = list("write", "file", c("x", "file", "...")),
    "writexl::write_xlsx" = list("write", "path", c("x", "path", "col_names", "format_headers", "use_zip64")),
    "openxlsx::read.xlsx" = list("read", "xlsxFile", c("xlsxFile", "sheet", "startRow", "colNames",
      "rowNames", "detectDates", "skipEmptyRows", "skipEmptyCols", "rows", "cols", "check.names",
      "sep.names", "namedRegion", "na.strings", "fillMergedCells")),
    "openxlsx::write.xlsx" = list("write", "file", c("x", "file", "asTable", "overwrite", "...")),
    "openxlsx::loadWorkbook" = list("read", "file", c("file", "xlsxFile", "isUnzipped", "na.convert")),
    "openxlsx::saveWorkbook" = list("write", "file", c("wb", "file", "overwrite", "returnValue")),
    "jsonlite::read_json" = list("read", "path", c("path", "simplifyVector", "...")),
    "jsonlite::write_json" = list("write", "path", c("x", "path", "...")),
    "ggplot2::ggsave" = list("write", "filename", c("filename", "plot", "device", "path", "..."))
  )
  stats::setNames(lapply(names(table), function(key) {
    parts <- strsplit(key, "::", fixed = TRUE)[[1L]]
    entry <- table[[key]]
    plot <- identical(key, "ggplot2::ggsave")
    search <- key %in% c("base::list.files", "base::dir", "base::Sys.glob")
    effect <- switch(key,
      "base::unlink" = "delete",
      "base::file.copy" = "transfer",
      "base::file.rename" = "transfer",
      "base::list.files" = "search",
      "base::dir" = "search",
      "base::Sys.glob" = "search",
      "data.table::fread" = "read",
      "data.table::fwrite" = "append_argument",
      "arrow::read_parquet" = "read",
      "arrow::read_feather" = "read",
      "arrow::read_ipc_file" = "read",
      "arrow::read_ipc_stream" = "read",
      "arrow::read_csv_arrow" = "read",
      "arrow::read_tsv_arrow" = "read",
      "arrow::read_delim_arrow" = "read",
      "arrow::read_json_arrow" = "read",
      "arrow::write_parquet" = "replace",
      "arrow::write_feather" = "replace",
      "arrow::write_ipc_file" = "replace",
      "arrow::write_ipc_stream" = "replace",
      "arrow::write_csv_arrow" = "replace",
      "arrow::open_dataset" = "dataset",
      "arrow::write_dataset" = "dataset",
      "qs::qread" = "read",
      "qs::qsave" = "replace",
      "writexl::write_xlsx" = "replace",
      "openxlsx::read.xlsx" = "read",
      "openxlsx::loadWorkbook" = "read",
      "openxlsx::saveWorkbook" = "workbook_write",
      "openxlsx::write.xlsx" = "workbook_write",
      "jsonlite::read_json" = "read",
      "jsonlite::write_json" = "replace",
      "ggplot2::ggsave" = "plot_save",
      NULL
    )
    list(
      package = parts[[1L]], name = parts[[2L]], operation = entry[[1L]],
      argument = entry[[2L]], formals = entry[[3L]],
      resource = if (plot) "plot" else if (search) "search" else "data", template = plot,
      literal_input = FALSE,
      runtime_target = if (!is.null(effect)) key,
      runtime_effect = effect
    )
  }), names(table))
}

io_path_fields <- function(rule) {
  if (!is.null(rule$paths)) return(if ("..." %in% rule$fields) rule$formals else rule$fields)
  if (is.null(rule$package) || is.null(rule$name)) return(rule$argument)
  key <- paste(rule$package, rule$name, sep = "::")
  c(rule$argument, switch(key,
    "base::file.copy" = "to",
    "base::file.rename" = "to",
    "data.table::fread" = c("input", "text", "cmd"),
    "arrow::write_csv_arrow" = "file",
    "openxlsx::loadWorkbook" = c("xlsxFile", "isUnzipped"),
    "ggplot2::ggsave" = "path"
  ))
}

select_io_path <- function(matched, rule) {
  fields <- io_path_fields(rule)
  present <- intersect(fields, matched$names)
  key <- paste(rule$package, rule$name, sep = "::")
  get_arg <- function(name) matched$args[[match(name, matched$names)]]
  error <- function(reason) list(expr = NULL, reason = reason)
  if (length(key) && key %in% c("base::list.files", "base::dir") && !"path" %in% present) {
    return(list(expr = ".", reason = NULL))
  }
  if (identical(key, "data.table::fread")) {
    present <- Filter(function(name) name == "input" || !is.null(get_arg(name)), present)
    if (length(present) > 1L) return(error("argument_matching_unresolved"))
    if (any(present %in% c("text", "cmd"))) return(error(if ("cmd" %in% present) "command_input_not_file" else "literal_data_not_file"))
    if (identical(present, "input")) {
      return(list(expr = get_arg("input"), reason = NULL, file_or_command = TRUE))
    }
  }
  if (identical(key, "arrow::write_csv_arrow") && "file" %in% present) {
    if (length(present) > 1L) return(error("argument_matching_unresolved"))
    return(list(expr = get_arg("file"), reason = NULL))
  }
  if (identical(key, "openxlsx::loadWorkbook") && "xlsxFile" %in% present) {
    directory_mode <- if ("isUnzipped" %in% present) get_arg("isUnzipped") else FALSE
    if (!identical(directory_mode, FALSE) && !identical(directory_mode, TRUE)) {
      return(error("argument_matching_unresolved"))
    }
    alternate <- get_arg("xlsxFile")
    if (!directory_mode && !is.null(alternate)) return(list(expr = alternate, reason = NULL))
  }
  if (!rule$argument %in% present) return(error("path_argument_omitted"))
  expr <- get_arg(rule$argument)
  if (identical(key, "ggplot2::ggsave") && "path" %in% present) {
    directory <- get_arg("path")
    if (!is.null(directory)) {
      expr <- call("if", as.call(list(quote(base::is.null), directory)), expr,
        as.call(list(quote(base::file.path), directory, expr))
      )
    }
  }
  list(expr = expr, reason = NULL)
}
