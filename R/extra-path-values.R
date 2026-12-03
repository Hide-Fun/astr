safe_format_string <- function(inputs) {
  fmt <- inputs[[1L]]
  if (!is.character(fmt) || anyNA(fmt) || !length(fmt)) return(FALSE)
  format <- "%(?:%|(?:[1-9][0-9]*[$])?[-+ #0]*[0-9]*(?:[.][0-9]+)?[diouxXfFeEgGaAs])"
  if (any(grepl("%", gsub(format, "", fmt, perl = TRUE), fixed = TRUE))) return(FALSE)
  directives <- unlist(regmatches(fmt, gregexpr(format, fmt, perl = TRUE)), use.names = FALSE)
  numbers <- unlist(regmatches(directives, gregexpr("[0-9]+", directives)), use.names = FALSE)
  if (length(numbers) && any(nchar(numbers) > 4L | as.numeric(numbers) > 1024)) return(FALSE)
  size <- max(c(1024, unlist(lapply(inputs[-1L], function(x) {
    if (is.character(x)) nchar(x, type = "bytes", allowNA = TRUE, keepNA = FALSE)
  }), use.names = FALSE)))
  max(c(length(fmt), lengths(inputs))) * (sum(nchar(fmt, type = "bytes")) + length(directives) * size) <= 1048576
}

fs_path_value <- function(inputs) {
  tags <- names(inputs) %or% rep("", length(inputs))
  ext <- which(tags == "ext")
  pieces <- if (length(ext)) inputs[-ext] else inputs
  extension <- if (length(ext) == 1L) inputs[[ext]] else ""
  lengths <- lengths(c(pieces, list(extension)))
  if (!length(pieces) || length(ext) > 1L || !is.character(extension) ||
      any(!lengths %in% c(1L, max(lengths)))) return(NULL)
  parts <- lapply(pieces, function(x) gsub(intToUtf8(92L), "/", as.character(x), fixed = TRUE))
  if (anyNA(unlist(parts)) || anyNA(extension) ||
      any(grepl("^//", parts[[1L]]))) return(NULL)
  output <- do.call(file.path, unname(parts))
  output <- gsub("/+", "/", output)
  output[output != "/"] <- sub("/$", "", output[output != "/"])
  suffix <- rep_len(extension, length(output))
  output[nzchar(suffix)] <- paste0(output[nzchar(suffix)], ".", suffix[nzchar(suffix)])
  output
}

glue_path_value <- function(inputs, env, limit) {
  tags <- names(inputs) %or% rep("", length(inputs))
  strings <- inputs[!nzchar(tags)]
  if (!length(strings) || anyDuplicated(tags[nzchar(tags)]) ||
      !all(vapply(strings, function(x) {
        is.character(x) && length(x) == 1L && !is.na(x) && !grepl("[[:cntrl:]]", x)
      }, logical(1)))) return(unknown_value("unsupported_glue_template"))
  options <- tags[startsWith(tags, ".")]
  if (any(!options %in% c(".sep", ".trim"))) return(unknown_value("unsupported_glue_options"))
  sep <- inputs[[".sep"]] %or% ""
  if (!is.character(sep) || length(sep) != 1L || is.na(sep) ||
      (!is.null(inputs[[".trim"]]) && !identical(inputs[[".trim"]], FALSE) &&
        !identical(inputs[[".trim"]], TRUE))) return(unknown_value("unsupported_glue_options"))
  local <- inputs[nzchar(tags) & !startsWith(tags, ".")]
  template <- paste(unlist(strings, use.names = FALSE), collapse = sep)
  token <- "\\{\\{|\\}\\}|\\{[[:blank:]]*[[:alpha:]_.][[:alnum:]_.]*[[:blank:]]*\\}|[{}]"
  matches <- gregexpr(token, template, perl = TRUE)[[1L]]
  if (matches[[1L]] == -1L) return(known_value(template))
  widths <- attr(matches, "match.length")
  if (length(matches) > limit) return(unknown_value("expansion_limit"))
  result <- character(length(matches) * 2L + 1L)
  cursor <- 1L
  for (i in seq_along(matches)) {
    start <- matches[[i]]
    end <- start + widths[[i]] - 1L
    result[[2L * i - 1L]] <- substr(template, cursor, start - 1L)
    part <- substr(template, start, end)
    if (part %in% c("{{", "}}")) {
      value <- substr(part, 1L, 1L)
    } else if (nchar(part) > 2L) {
      name <- trimws(substr(part, 2L, nchar(part) - 1L))
      binding <- if (name %in% names(local)) known_value(local[[name]]) else env[[name]]
      if (!identical(binding$kind, "constant") || isTRUE(binding$project_path) ||
          length(binding$value) != 1L || !is.atomic(binding$value)) {
        return(unknown_value("glue_binding_unresolved"))
      }
      value <- if (is.na(binding$value)) "NA" else as.character(binding$value)
    } else {
      return(unknown_value("unsupported_glue_template"))
    }
    result[[2L * i]] <- value
    cursor <- end + 1L
  }
  result[[length(result)]] <- substr(template, cursor, nchar(template))
  if (sum(nchar(result, type = "bytes")) > 1048576) return(unknown_value("expansion_limit"))
  known_value(paste0(result, collapse = ""))
}
