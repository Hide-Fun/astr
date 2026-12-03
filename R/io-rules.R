io_rules <- function() {
  definitions <- list(
    base = list(
      read = c(readRDS = "file", load = "file", readLines = "con"),
      write = c(
        saveRDS = "file",
        save = "file",
        writeLines = "con",
        sink = "file"
      ),
      source = c(source = "file", sys.source = "file")
    ),
    utils = list(
      read = c(
        read.table = "file",
        read.csv = "file",
        read.csv2 = "file",
        read.delim = "file",
        read.delim2 = "file"
      ),
      write = c(write.table = "file", write.csv = "file", write.csv2 = "file")
    ),
    grDevices = list(
      write = c(
        pdf = "file",
        postscript = "file",
        svg = "filename",
        png = "filename",
        jpeg = "filename",
        tiff = "filename",
        bmp = "filename",
        cairo_pdf = "filename",
        cairo_ps = "filename"
      )
    ),
    readr = list(
      read = c(
        read_csv = "file",
        read_csv2 = "file",
        read_tsv = "file",
        read_delim = "file",
        read_table = "file",
        read_fwf = "file",
        read_log = "file",
        read_lines = "file",
        read_lines_raw = "file",
        read_file = "file",
        read_file_raw = "file",
        read_rds = "file"
      ),
      write = c(
        write_csv = "file",
        write_csv2 = "file",
        write_tsv = "file",
        write_delim = "file",
        write_excel_csv = "file",
        write_excel_csv2 = "file",
        write_lines = "file",
        write_file = "file",
        write_rds = "file"
      )
    ),
    readxl = list(
      read = c(read_excel = "path", read_xls = "path", read_xlsx = "path")
    ),
    ragg = list(
      write = c(
        agg_png = "filename",
        agg_jpeg = "filename",
        agg_tiff = "filename",
        agg_ppm = "filename",
        agg_webp = "filename",
        agg_webp_anim = "filename"
      )
    )
  )
  rules <- list()
  for (package in names(definitions)) {
    for (operation in names(definitions[[package]])) {
      for (name in names(definitions[[package]][[operation]])) {
        signature_name <- if (name %in% c("write.csv", "write.csv2")) {
          "write.table"
        } else {
          name
        }
        argument <- unname(definitions[[package]][[operation]][[name]])
        device <- package %in% c("grDevices", "ragg")
        # Static scans must not load optional packages or run their .onLoad().
        # Only the stable leading arguments are needed for these path rules;
        # runtime wrappers retain the installed function's actual formals.
        signature <- if (package %in% c("base", "utils", "grDevices")) {
          names(formals(getExportedValue(package, signature_name)))
        } else {
          c(
            if (package == "readr" && operation == "write") "x",
            argument,
            "..."
          )
        }
        rules[[paste(package, name, sep = "::")]] <- list(
          package = package,
          name = name,
          argument = argument,
          operation = if (operation == "source") "read" else operation,
          resource = if (operation == "source") {
            "code"
          } else if (device) {
            "plot"
          } else {
            "data"
          },
          formals = signature,
          template = device,
          literal_input = package == "readr" &&
            operation == "read" &&
            name != "read_rds",
          runtime_target = paste(
            package,
            if (
              name %in% c("read.csv", "read.csv2", "read.delim", "read.delim2")
            ) {
              "read.table"
            } else {
              signature_name
            },
            sep = "::"
          ),
          runtime_effect = if (device) {
            "device_open"
          } else if (name == "sink") {
            "stream_open"
          } else if (operation == "write") {
            if (
              signature_name == "write.table" ||
                (package == "readr" && name != "write_rds")
            ) {
              "append_argument"
            } else {
              "replace"
            }
          } else {
            "read"
          }
        )
      }
    }
  }
  rules
}

match_io_arguments <- function(call, rule) {
  args <- as.list(call)[-1L]
  arg_names <- names(args)
  if (is.null(arg_names)) {
    arg_names <- rep("", length(args))
  }
  arg_names[is.na(arg_names)] <- ""
  # Spliced dots could supply or duplicate the path argument.
  if (
    any(vapply(
      args,
      function(x) {
        missing(x) || identical(x, quote(expr = )) || identical(x, quote(...))
      },
      logical(1)
    ))
  ) {
    return(NULL)
  }
  positions <- match_io_tags(arg_names, rule$formals)
  if (is.null(positions)) NULL else list(args = args, names = positions)
}

match_io_tags <- function(arg_names, signature) {
  named <- arg_names[nzchar(arg_names)]
  if (anyDuplicated(named)) {
    return(NULL)
  }
  before_dots <- if ("..." %in% signature) {
    utils::head(signature, match("...", signature) - 1L)
  } else {
    signature
  }
  unknown_names <- setdiff(named, signature)
  if (
    any(vapply(
      unknown_names,
      function(x) any(startsWith(before_dots, x)),
      logical(1)
    )) ||
      (length(unknown_names) && !"..." %in% signature)
  ) {
    return(NULL)
  }
  available <- setdiff(before_dots, named)
  unnamed <- which(!nzchar(arg_names))
  count <- min(length(available), length(unnamed))
  arg_names[unnamed[seq_len(count)]] <- available[seq_len(count)]
  arg_names
}

path_argument <- function(call, rule) {
  matched <- match_io_arguments(call, rule)
  if (is.null(matched)) {
    return(list(expr = NULL, reason = "argument_matching_unresolved"))
  }
  index <- match(rule$argument, matched$names)
  if (is.na(index)) {
    return(list(expr = NULL, reason = "path_argument_omitted"))
  }
  list(expr = matched$args[[index]], reason = NULL)
}

index_io_rules <- function(rules) {
  qualified <- vapply(rules, function(rule) {
    paste(rule$package, rule$name, sep = "::")
  }, "")
  names <- vapply(rules, `[[`, "", "name")
  project <- vapply(rules, function(rule) identical(rule$package, "project"), logical(1))
  precedence <- c(which(project), which(!project))
  providers <- precedence[!duplicated(names[precedence])]
  list(
    qualified = list2env(stats::setNames(rules, qualified), parent = emptyenv()),
    unqualified = list2env(
      stats::setNames(rules[providers], names[providers]),
      parent = emptyenv()
    )
  )
}

lookup_io_rule <- function(index, call) {
  if (is.null(call$name)) {
    return(NULL)
  }
  if (is.null(call$package)) {
    get0(call$name, index$unqualified, inherits = FALSE)
  } else {
    key <- paste(call$package, call$name, sep = "::")
    if (nchar(key, type = "bytes") <= 10000L) {
      get0(key, index$qualified, inherits = FALSE)
    }
  }
}
