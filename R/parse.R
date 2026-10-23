diagnostic <- function(code, script, message, location = NULL, expression = NULL) {
  list(code = code, script = script, message = message,
       location = location, expression = expression)
}

bound_names <- function(ast) {
  result <- character()
  visit <- function(node) {
    if (missing(node)) return(invisible(NULL))
    if (is.call(node)) {
      name <- if (is.symbol(node[[1L]])) as.character(node[[1L]]) else ""
      if (name %in% c("<-", "<<-", "=")) {
        if (is.symbol(node[[2L]])) result <<- c(result, as.character(node[[2L]]))
      }
      if (name %in% c("->", "->>")) {
        if (is.symbol(node[[3L]])) result <<- c(result, as.character(node[[3L]]))
      }
      if (name == "function") result <<- c(result, names(node[[2L]]))
      if (name == "for") result <<- c(result, as.character(node[[2L]]))
    }
    if (is.call(node) || is.expression(node) || is.pairlist(node) || is.list(node)) {
      for (i in seq_along(node)) visit(node[[i]])
    }
    invisible(NULL)
  }
  visit(ast)
  unique(result)
}

call_identity <- function(head) {
  if (is.symbol(head)) return(list(name = as.character(head), package = NULL))
  if (is.call(head) && length(head) == 3L && is.symbol(head[[1L]]) &&
      as.character(head[[1L]]) %in% c("::", ":::")) {
    if ((is.symbol(head[[2L]]) || is.character(head[[2L]])) &&
        (is.symbol(head[[3L]]) || is.character(head[[3L]]))) {
      return(list(name = as.character(head[[3L]]), package = as.character(head[[2L]])))
    }
  }
  list(name = NULL, package = NULL)
}

parse_script <- function(relative, root, rules) {
  full <- file.path(root, relative)
  script <- list(path = relative, status = "parsed", md5 = NULL)
  failure <- function(code, message, status) {
    script$status <- status
    list(script = script, io = list(), diagnostics = list(diagnostic(code, relative, message)))
  }
  if (!file.exists(full)) return(failure("file_unreadable", "Source file is missing or unreadable.", "read_error"))
  physical <- normalizePath(full, winslash = "/", mustWork = FALSE)
  link <- Sys.readlink(full)
  if ((!is.na(link) && nzchar(link)) || !is_within(physical, root)) {
    return(failure("source_not_followed", "Symbolic or out-of-root source was not followed.", "not_followed"))
  }
  lines <- tryCatch({
    bytes <- readBin(full, "raw", n = file.info(full)$size)
    if (any(bytes == as.raw(0))) stop("Source contains an embedded NUL byte.", call. = FALSE)
    text <- rawToChar(bytes)
    Encoding(text) <- "UTF-8"
    strsplit(text, "\r\n|\n|\r", perl = TRUE)[[1L]]
  }, error = identity)
  if (inherits(lines, "error")) return(failure("file_unreadable", conditionMessage(lines), "read_error"))
  script$md5 <- unname(tools::md5sum(full))
  source <- srcfilecopy(relative, lines, isFile = FALSE)
  ast <- tryCatch(parse(text = lines, srcfile = source, keep.source = TRUE, encoding = "UTF-8"), error = identity)
  if (inherits(ast, "error")) return(failure("parse_error", conditionMessage(ast), "parse_error"))
  data <- utils::getParseData(ast, includeText = FALSE)
  if (is.null(data) || !nrow(data)) return(list(script = script, io = list(), diagnostics = list()))
  children <- split(seq_len(nrow(data)), data$parent)
  row_for <- function(id) match(id, data$id)
  child_rows <- function(id) {
    rows <- children[[as.character(id)]]
    rows[data$token[rows] != "COMMENT"]
  }
  text_at <- function(id) utils::getParseText(data, id)[[1L]]
  locations <- function(row) list(line = data$line1[[row]], column = data$col1[[row]],
                                end_line = data$line2[[row]], end_column = data$col2[[row]])
  calls <- list()
  for (row in which(data$token == "expr")) {
    ch <- child_rows(data$id[[row]])
    if (length(ch) >= 3L && data$token[ch[[1L]]] == "expr" && data$token[ch[[2L]]] == "'('") {
      head <- parse(text = text_at(data$id[ch[[1L]]]), keep.source = FALSE)[[1L]]
      calls[[as.character(data$id[[row]])]] <- c(call_identity(head), list(row = row))
    }
  }
  shadows <- bound_names(ast)
  changed_wd <- any(vapply(calls, function(x) identical(x$name, "setwd"), logical(1)))
  io <- list()
  diagnostics <- list()
  for (id in names(calls)) {
    item <- calls[[id]]
    row <- item$row
    expression <- text_at(as.integer(id))
    location <- locations(row)
    context <- character()
    parent <- data$parent[[row]]
    piped <- FALSE
    while (parent > 0L) {
      ch <- child_rows(parent)
      tokens <- data$token[ch]
      if ("FUNCTION" %in% tokens) context <- c(context, "function")
      if ("IF" %in% tokens) context <- c(context, "conditional")
      if (any(c("FOR", "WHILE", "REPEAT") %in% tokens)) context <- c(context, "loop")
      if ("PIPE" %in% tokens || any(tokens == "SPECIAL")) piped <- TRUE
      ancestor <- calls[[as.character(parent)]]
      if (!is.null(ancestor) && isTRUE(ancestor$name %in% c("quote", "substitute", "expression", "bquote", "alist"))) {
        context <- c(context, "quoted")
      }
      parent <- data$parent[[row_for(parent)]]
    }
    context <- unique(context)
    matching <- Filter(function(rule) identical(rule$name, item$name) &&
                         (is.null(item$package) || identical(rule$package, item$package)), rules)
    reason <- if (!length(matching)) "unsupported_call" else if (
      is.null(item$package) && item$name %in% shadows) "shadowed_function" else NULL
    if (!is.null(reason)) {
      diagnostics[[length(diagnostics) + 1L]] <- diagnostic(
        reason, relative, "Call is not interpreted as a known file operation.", location, expression)
      next
    }
    rule <- matching[[1L]]
    arg <- if (piped) list(expr = NULL, reason = "pipe_unsupported") else {
      call <- parse(text = expression, keep.source = FALSE)[[1L]]
      path_argument(call, rule)
    }
    path <- literal_path(arg$expr, root, context, changed_wd, rule$template, arg$reason)
    record <- list(id = paste(relative, location$line, location$column, id, sep = ":"),
                   script = relative, call = expression, rule = paste(rule$package, rule$name, sep = "::"),
                   operation = rule$operation, resource = rule$resource, location = location,
                   context = as.list(context), evidence = "static", execution = "not_observed",
                   binding = if (is.null(item$package)) "assumed_standard" else "namespace_qualified",
                   path = path)
    io[[length(io) + 1L]] <- record
    if (!is.null(path$reason)) diagnostics[[length(diagnostics) + 1L]] <- diagnostic(
      path$reason, relative, "File path could not be fully anchored under the supported rules.", location, expression)
  }
  list(script = script, io = io, diagnostics = diagnostics)
}
