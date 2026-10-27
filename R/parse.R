diagnostic <- function(
  code,
  script,
  message,
  location = NULL,
  expression = NULL
) {
  list(
    code = code,
    script = script,
    message = message,
    location = location,
    expression = expression
  )
}

bound_names <- function(ast) {
  result <- character()
  visit <- function(node) {
    if (missing(node)) {
      return(invisible(NULL))
    }
    if (is.call(node)) {
      name <- if (is.symbol(node[[1L]])) as.character(node[[1L]]) else ""
      if (name %in% c("<-", "<<-", "=")) {
        if (is.symbol(node[[2L]])) {
          result <<- c(result, as.character(node[[2L]]))
        }
      }
      if (name %in% c("->", "->>")) {
        if (is.symbol(node[[3L]])) {
          result <<- c(result, as.character(node[[3L]]))
        }
      }
      if (name == "function") {
        result <<- c(result, names(node[[2L]]))
      }
      if (name == "for") result <<- c(result, as.character(node[[2L]]))
    }
    if (
      is.call(node) || is.expression(node) || is.pairlist(node) || is.list(node)
    ) {
      for (i in seq_along(node)) {
        visit(node[[i]])
      }
    }
    invisible(NULL)
  }
  visit(ast)
  unique(result)
}

call_identity <- function(head) {
  if (is.symbol(head)) {
    return(list(name = as.character(head), package = NULL))
  }
  if (
    is.call(head) &&
      length(head) == 3L &&
      is.symbol(head[[1L]]) &&
      as.character(head[[1L]]) %in% c("::", ":::")
  ) {
    if (
      (is.symbol(head[[2L]]) || is.character(head[[2L]])) &&
        (is.symbol(head[[3L]]) || is.character(head[[3L]]))
    ) {
      return(list(
        name = as.character(head[[3L]]),
        package = as.character(head[[2L]])
      ))
    }
  }
  list(name = NULL, package = NULL)
}

parse_script <- function(relative, root, rules, limit) {
  full <- file.path(root, relative)
  script <- list(path = relative, status = "parsed", md5 = NULL)
  failure <- function(code, message, status) {
    script$status <- status
    list(
      script = script,
      io = list(),
      diagnostics = list(diagnostic(code, relative, message))
    )
  }
  if (!file.exists(full)) {
    return(failure(
      "file_unreadable",
      "Source file is missing or unreadable.",
      "read_error"
    ))
  }
  physical <- normalizePath(full, winslash = "/", mustWork = FALSE)
  link <- Sys.readlink(full)
  if ((!is.na(link) && nzchar(link)) || !is_within(physical, root)) {
    return(failure(
      "source_not_followed",
      "Symbolic or out-of-root source was not followed.",
      "not_followed"
    ))
  }
  lines <- tryCatch(
    {
      bytes <- readBin(full, "raw", n = file.info(full)$size)
      if (any(bytes == as.raw(0))) {
        stop("Source contains an embedded NUL byte.", call. = FALSE)
      }
      text <- rawToChar(bytes)
      Encoding(text) <- "UTF-8"
      strsplit(text, "\r\n|\n|\r", perl = TRUE)[[1L]]
    },
    error = identity
  )
  if (inherits(lines, "error")) {
    return(failure("file_unreadable", conditionMessage(lines), "read_error"))
  }
  script$md5 <- unname(tools::md5sum(full))
  source <- srcfilecopy(relative, lines, isFile = FALSE)
  ast <- tryCatch(
    parse(
      text = lines,
      srcfile = source,
      keep.source = TRUE,
      encoding = "UTF-8"
    ),
    error = identity
  )
  if (inherits(ast, "error")) {
    return(failure("parse_error", conditionMessage(ast), "parse_error"))
  }
  data <- utils::getParseData(ast, includeText = FALSE)
  if (is.null(data) || !nrow(data)) {
    return(list(script = script, io = list(), diagnostics = list()))
  }
  children <- split(seq_len(nrow(data)), data$parent)
  children <- lapply(children, function(rows) {
    rows[data$token[rows] != "COMMENT"]
  })
  child_index <- list2env(children, parent = emptyenv())
  row_index <- seq_len(nrow(data))
  names(row_index) <- as.character(data$id)
  row_for <- function(id) unname(row_index[as.character(id)])
  child_rows <- function(id) {
    get0(
      as.character(id),
      child_index,
      inherits = FALSE,
      ifnotfound = integer()
    )
  }
  text_cache <- new.env(parent = emptyenv())
  text_at <- function(id) {
    key <- as.character(id)
    if (!exists(key, text_cache, inherits = FALSE)) {
      assign(key, utils::getParseText(data, id)[[1L]], text_cache)
    }
    get(key, text_cache, inherits = FALSE)
  }
  locations <- function(row) {
    list(
      line = data$line1[[row]],
      column = data$col1[[row]],
      end_line = data$line2[[row]],
      end_column = data$col2[[row]]
    )
  }
  calls <- list()
  for (row in which(data$token == "expr")) {
    ch <- child_rows(data$id[[row]])
    if (
      length(ch) >= 3L &&
        data$token[ch[[1L]]] == "expr" &&
        data$token[ch[[2L]]] == "'('"
    ) {
      head <- parse(text = text_at(data$id[ch[[1L]]]), keep.source = FALSE)[[
        1L
      ]]
      calls[[as.character(data$id[[row]])]] <- c(
        call_identity(head),
        list(row = row)
      )
    }
  }
  cache <- new.env(parent = emptyenv())
  ast_at <- function(id) {
    key <- as.character(id)
    if (!exists(key, cache, inherits = FALSE)) {
      value <- tryCatch(
        parse(text = text_at(id), keep.source = FALSE)[[1L]],
        error = function(e) as.name("..astr_unparsed..")
      )
      assign(key, list(value), cache)
    }
    get(key, cache, inherits = FALSE)[[1L]]
  }
  has_control <- function(id) {
    pending <- id
    while (length(pending)) {
      current <- pending[[1L]]
      pending <- pending[-1L]
      rows <- child_rows(current)
      if (any(data$token[rows] %in% c("BREAK", "NEXT"))) {
        return(TRUE)
      }
      pending <- c(pending, data$id[rows])
    }
    FALSE
  }
  tree <- list(
    script = relative,
    data = data,
    children = child_rows,
    text = text_at,
    ast = ast_at,
    calls = calls,
    has_control = has_control,
    location = function(id) locations(row_for(id))
  )
  analyzed <- analyze_flow(tree, ast, rules, root, limit)
  list(script = script, io = analyzed$io, diagnostics = analyzed$diagnostics)
}
