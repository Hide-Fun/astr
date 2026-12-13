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

is_function_token <- function(tokens) {
  tokens %in% c("FUNCTION", "'\\\\'")
}

# Align concrete expression children with their semantic AST counterparts.
# Separators, named-argument tags and omitted arguments have no expr row.
index_parse_ast <- function(ast, data, child_rows) {
  indexed <- new.env(parent = emptyenv())
  expression <- data$token %in% c("expr", "expr_or_assign_or_help")
  expression_rows <- function(rows) {
    rows[expression[rows]]
  }
  present_arguments <- function(values) {
    Filter(function(value) !missing(value) && !identical(value, quote(expr = )), values)
  }
  # R lowers a native pipe by inserting its left operand into the right
  # call. Recover the original arguments before aligning source locations.
  pipe_operands <- function(rhs, value) {
    rows <- child_rows(data$id[[rhs]])
    tokens <- data$token[rows]
    parts <- as.list(value)
    if (length(tokens) >= 3L && tokens[[1L]] == "expr" && tokens[[2L]] == "'('") {
      candidates <- expression_rows(rows)[-1L]
      placeholder <- vapply(candidates, function(row) {
        children <- child_rows(data$id[[row]])
        identical(data$token[children], "PLACEHOLDER")
      }, logical(1))
      if (any(placeholder)) {
        position <- match(candidates[placeholder], rows)
        argument <- 2L + sum(which(tokens == "','") < position)
        right <- parts
        right[[argument]] <- as.name("..astr_unparsed..")
      } else {
        argument <- 2L
        right <- parts[-argument]
      }
      return(list(parts[[argument]], as.call(right)))
    }
    if (length(tokens) >= 2L && tokens[[2L]] %in% c("'['", "LBB", "'$'", "'@'")) {
      lhs <- rows[[1L]]
      child_tokens <- data$token[child_rows(data$id[[lhs]])]
      if (identical(child_tokens, "PLACEHOLDER")) {
        left <- parts[[2L]]
        parts[[2L]] <- as.name("..astr_unparsed..")
      } else {
        operands <- pipe_operands(lhs, parts[[2L]])
        if (is.null(operands)) {
          return(NULL)
        }
        left <- operands[[1L]]
        parts[2L] <- operands[2L]
      }
      return(list(left, as.call(parts)))
    }
    NULL
  }
  visit <- function(row, value) {
    id <- data$id[[row]]
    rows <- child_rows(id)
    tokens <- data$token[rows]
    assign(as.character(id), list(value), indexed)
    children <- expression_rows(rows)
    if ("PIPE" %in% tokens) {
      operands <- pipe_operands(children[[2L]], value)
      if (!is.null(operands)) {
        visit(children[[1L]], operands[[1L]])
        visit(children[[2L]], operands[[2L]])
      }
      return(invisible(NULL))
    }
    if (!is.call(value)) {
      return(invisible(NULL))
    }
    if (any(is_function_token(tokens))) {
      values <- c(present_arguments(as.list(value[[2L]])), list(value[[3L]]))
    } else if ("FOR" %in% tokens) {
      condition <- rows[tokens == "forcond"]
      children <- c(expression_rows(child_rows(data$id[[condition]])), children)
      values <- as.list(value)[3:4]
    } else if ("RIGHT_ASSIGN" %in% tokens) {
      values <- as.list(value)[c(3L, 2L)]
    } else if (any(tokens %in% c("'$'", "'@'"))) {
      values <- as.list(value)[2L]
    } else if (
      length(tokens) >= 3L && tokens[[1L]] == "expr" && tokens[[2L]] == "'('"
    ) {
      values <- present_arguments(as.list(value))
    } else {
      values <- present_arguments(as.list(value)[-1L])
    }
    if (length(children) == length(values)) {
      for (i in seq_along(children)) {
        visit(children[[i]], values[[i]])
      }
    }
    invisible(NULL)
  }
  roots <- expression_rows(child_rows(0L))
  if (length(roots) != length(ast)) {
    return(indexed)
  }
  for (i in seq_along(roots)) {
    visit(roots[[i]], ast[[i]])
  }
  indexed
}

read_script_input <- function(relative, root) {
  full <- file.path(root, relative)
  script <- list(path = relative, key = script_key(relative), status = "parsed", md5 = NULL)
  failure <- function(code, message, status) {
    script$status <- status
    list(
      script = script,
      lines = NULL,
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
  bytes <- tryCatch(
    {
      bytes <- readBin(full, "raw", n = file.info(full)$size)
      if (any(bytes == as.raw(0))) {
        stop("Source contains an embedded NUL byte.", call. = FALSE)
      }
      bytes
    },
    error = identity
  )
  if (inherits(bytes, "error")) {
    return(failure("file_unreadable", conditionMessage(bytes), "read_error"))
  }
  script$md5 <- if ("bytes" %in% names(formals(tools::md5sum))) {
    astr_hash(list(bytes))[[1L]]
  } else astr_hash(full, files = TRUE)
  list(script = script, bytes = bytes, diagnostics = list())
}

summarize_script <- function(input, rule_index, limit, levels = character()) {
  script <- input$script
  relative <- script$path
  empty_summary <- function() {
    list(
      script = script, io = list(), definitions = list(), program = list(), shadows = character(),
      equivalence = list(),
      symbols = list(bindings = list(), references = list(), uncertainty = list()),
      diagnostics = input$diagnostics
    )
  }
  if (script$status != "parsed") {
    return(empty_summary())
  }
  text <- rawToChar(input$bytes)
  Encoding(text) <- "UTF-8"
  lines <- strsplit(text, "\r\n|\n|\r", perl = TRUE)[[1L]]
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
    script$status <- "parse_error"
    input$diagnostics <- list(diagnostic("parse_error", relative, conditionMessage(ast)))
    return(empty_summary())
  }
  data <- utils::getParseData(ast)
  if (is.null(data) || !nrow(data)) {
    return(empty_summary())
  }
  # Parse IDs are dense integers. Build a direct lookup once, retaining
  # parent 0 for the top-level expressions and source order within a node.
  rows <- which(data$token != "COMMENT")
  groups <- split(rows, data$parent[rows])
  children <- vector("list", max(data$id) + 1L)
  children[as.integer(names(groups)) + 1L] <- groups
  row_by_id <- integer(max(data$id))
  row_by_id[data$id] <- seq_len(nrow(data))
  row_for <- function(id) row_by_id[[id]]
  token_text <- data$text
  long_strings <- which(data$token == "STR_CONST" & startsWith(token_text, "["))
  token_text[long_strings] <- utils::getParseText(data, data$id[long_strings])
  child_rows <- function(id) children[[id + 1L]] %or% integer()
  text_cache <- new.env(parent = emptyenv())
  # getParseText indexes a data frame by row name for every expression.
  # Use the existing numeric row index; delegate tab expansion to R.
  tabs <- grepl("\t", lines, fixed = TRUE)
  source_text <- function(id) {
    row <- row_for(id)
    if (nzchar(token_text[[row]])) return(token_text[[row]])
    first <- data$line1[[row]]
    last <- data$line2[[row]]
    if (tabs[[first]] || tabs[[last]]) return(utils::getParseText(data, id)[[1L]])
    start <- data$col1[[row]]
    end <- data$col2[[row]]
    if (first == last) return(substr(lines[[first]], start, end))
    slice <- lines[first:last]
    slice[[1L]] <- substring(slice[[1L]], start)
    slice[[length(slice)]] <- substr(slice[[length(slice)]], 1L, end)
    paste(slice, collapse = "\n")
  }
  text_at <- function(id) {
    key <- as.character(id)
    if (!exists(key, text_cache, inherits = FALSE)) {
      assign(key, source_text(id), text_cache)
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
  cache <- index_parse_ast(ast, data, child_rows)
  ast_at <- function(id) {
    value <- get0(as.character(id), cache, inherits = FALSE)
    if (is.null(value)) as.name("..astr_unparsed..") else value[[1L]]
  }
  calls <- list()
  # Only a parent containing an opening parenthesis can be a call.
  possible <- unique(data$parent[data$token == "'('"])
  for (row in which(data$token == "expr" & data$id %in% possible)) {
    ch <- child_rows(data$id[[row]])
    if (
      length(ch) >= 3L &&
        data$token[ch[[1L]]] == "expr" &&
        data$token[ch[[2L]]] == "'('"
    ) {
      head <- ast_at(data$id[ch[[1L]]])
      calls[[as.character(data$id[[row]])]] <- c(
        call_identity(head),
        list(row = row)
      )
    }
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
  shadows <- bound_names(ast)
  automatic <- infer_entry(ast, input$root, relative, shadows, limit)
  if (!is.null(automatic)) {
    if (is.null(input$launch)) input$launch <- automatic
    else input$launch$bindings <- c(input$launch$bindings,
      automatic$bindings[setdiff(names(automatic$bindings), names(input$launch$bindings))])
  }
  pipe_binding <- "..astr_pipe_value.."
  if (any(data$token == "SPECIAL" & data$text == "%>%")) {
    used_names <- all.names(ast, unique = TRUE)
    while (pipe_binding %in% used_names) pipe_binding <- paste0(pipe_binding, ".")
  }
  tree <- list(
    script = relative,
    launch = input$launch,
    shadows = shadows,
    data = data,
    row_by_id = row_by_id,
    token_text = token_text,
    children = child_rows,
    text = text_at,
    ast = ast_at,
    has_ast = function(id) exists(as.character(id), cache, inherits = FALSE),
    calls = list2env(calls, parent = emptyenv()), call_ids = names(calls),
    pipe_binding = pipe_binding,
    has_control = has_control,
    location = function(id) locations(row_for(id))
  )
  analyzed <- analyze_flow(tree, shadows, rule_index, limit)
  tree$pipe_calls <- analyzed$pipe_calls
  identities <- script_identities(tree, analyzed$io, analyzed$io_nodes, rule_index)
  symbols <- compile_script_symbols(tree, identities$definitions, shadows)
  equivalence <- if (length(levels)) equivalence_tokens(tree, identities$definitions, levels) else list()
  definition_keys <- stats::setNames(
    vapply(identities$definitions, `[[`, "", "key"),
    as.character(vapply(identities$definitions, `[[`, 1L, "node"))
  )
  identities$definitions <- lapply(identities$definitions, function(definition) {
    definition["scope"] <- list(if (!is.null(definition$owner)) unname(definition_keys[[as.character(definition$owner)]]))
    definition$node <- definition$owner <- NULL
    definition
  })
  identities <- hash_static_identities(identities$definitions, identities$io)
  program <- compile_script_program(tree, analyzed$io, analyzed$io_nodes, rule_index, definition_keys)
  operands <- stats::setNames(lapply(analyzed$io_nodes, function(id) {
    sort_keys(all.names(tree$ast(id), unique = TRUE))
  }), vapply(analyzed$io, `[[`, "", "id"))
  list(
    script = script, io = identities$io, definitions = identities$definitions,
    hints = path_hints(tree, analyzed, symbols, limit),
    entry = automatic, inference_text = if (!is.null(automatic) || length(identities$definitions)) text,
    program = program, working_directory = input$launch$constants$cwd, operands = operands,
    shadows = shadows,
    symbols = symbols,
    equivalence = equivalence,
    diagnostics = analyzed$diagnostics
  )
}

# The summary distinguishes an unresolved working directory from a path that
# can be anchored once the project root is supplied.
materialize_script <- function(summary, root) {
  materialize_path <- function(path) {
    for (j in seq_along(path$candidates)) {
      candidate <- path$candidates[[j]]
      if (identical(candidate$base_directory, "")) {
        candidate$base_directory <- root
        candidate$anchored_path <- file.path(root, candidate$value)
        path$candidates[[j]] <- candidate
      }
    }
    finish_path_result(path)
  }
  for (i in seq_along(summary$io)) {
    summary$io[[i]]$path <- materialize_path(summary$io[[i]]$path)
    if (!is.null(summary$io[[i]]$destination)) {
      summary$io[[i]]$destination <- materialize_path(summary$io[[i]]$destination)
    }
  }
  summary
}
