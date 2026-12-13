# Serializable operands for the file join. Calls carry their binding identity
# and argument tags, and operands never reach R's evaluator.
compile_path_operand <- function(expr) {
  if (missing(expr) || identical(expr, quote(expr = ))) {
    return(list(op = "missing"))
  }
  if (is.null(expr) || (is.atomic(expr) && !is.object(expr))) {
    return(list(op = "literal", value = unname(expr)))
  }
  if (is.symbol(expr)) {
    return(list(op = "symbol", name = as.character(expr)))
  }
  if (!is.call(expr)) {
    return(list(op = "unsupported"))
  }
  if (is_magrittr_value_pipe(expr, character())) {
    lowered <- magrittr_rhs(expr[[3L]], expr[[2L]])
    if (!is.null(lowered)) {
      return(list(op = "magrittr", lowered = compile_path_operand(lowered)))
    }
  }
  identity <- call_identity(expr[[1L]])
  if (is.null(identity$name) || identical(identity$name, "function")) {
    return(list(op = "unsupported"))
  }
  list(op = "call", identity = identity, arguments = lapply(as.list(expr)[-1L], compile_path_operand))
}

evaluate_path_operand <- function(operand, env, shadows, limit) {
  budget <- new.env(parent = emptyenv())
  budget$remaining <- limit
  as_expression <- function(node) {
    switch(node$op,
      literal = node$value,
      symbol = as.name(node$name),
      call = {
        identity <- node$identity
        head <- if (is.null(identity$package)) as.name(identity$name) else
          call("::", as.name(identity$package), as.name(identity$name))
        as.call(c(list(head), lapply(node$arguments, as_expression)))
      },
      quote(..astr_unsupported_operand..())
    )
  }
  visit <- function(node, depth) {
    if (budget$remaining <= 0L || depth >= min(limit, 50L)) {
      return(unknown_value("expansion_limit"))
    }
    budget$remaining <- budget$remaining - 1L
    if (node$op == "literal") {
      value <- node$value
      if (length(value) > limit ||
          (is.character(value) && sum(nchar(value, type = "bytes"), na.rm = TRUE) > 1048576)) {
        return(unknown_value("expansion_limit"))
      }
      return(known_value(value))
    }
    if (node$op == "symbol") {
      return(env[[node$name]] %or% unknown_value("unbound_symbol"))
    }
    if (node$op == "magrittr") {
      if ("%>%" %in% c(names(env), shadows)) {
        return(unknown_value("shadowed_path_function"))
      }
      return(visit(node$lowered, depth + 1L))
    }
    if (node$op != "call") {
      return(unknown_value(if (node$op == "missing") "missing_value" else "unsupported_path_expression"))
    }
    name <- node$identity$name
    args <- node$arguments
    if (identical(name, "(") && length(args) == 1L) {
      return(visit(args[[1L]], depth + 1L))
    }
    if (identical(name, "if") && length(args) %in% c(2L, 3L)) {
      condition <- visit(args[[1L]], depth + 1L)
      if (condition$kind != "constant" || !is.logical(condition$value) ||
          length(condition$value) != 1L || is.na(condition$value)) {
        return(unknown_value("condition_unresolved"))
      }
      if (condition$value) return(visit(args[[2L]], depth + 1L))
      return(if (length(args) == 3L) visit(args[[3L]], depth + 1L) else known_value(NULL))
    }
    binding <- if (is.null(node$identity$package)) env[[name]]
    if (identical(binding$kind, "function_definition")) {
      if (any(vapply(args, function(arg) arg$op == "missing", logical(1)))) {
        return(unknown_value("helper_arguments_unresolved"))
      }
      frame <- lapply(env, function(value) {
        if (identical(value$kind, "function_definition")) function_value(value$syntax) else value
      })
      return(evaluate_helper(as_expression(node), binding$syntax, frame, frame,
                             union(shadows, binding$shadows), limit, depth + 1L, budget))
    }
    if (!is_path_function(node$identity, env, shadows)) {
      reason <- if (name %in% c(names(env), shadows)) {
        "shadowed_path_function"
      } else {
        "unsupported_path_expression"
      }
      return(unknown_value(reason))
    }
    values <- lapply(args, visit, depth = depth + 1L)
    apply_path_values(path_function_name(node$identity, env, shadows), values, limit, env)
  }
  visit(operand, 0L)
}

compile_script_program <- function(tree, io, io_nodes, rule_index, definition_keys) {
  data <- tree$data
  expressions <- data$token %in% c("expr", "expr_or_assign_or_help")
  io_ids <- stats::setNames(vapply(io, `[[`, "", "id"), as.character(io_nodes))
  compile <- function(row) {
    id <- data$id[[row]]
    children <- tree$children(id)
    tokens <- data$token[children]
    value <- tree$ast(id)
    if (!tree$has_ast(id)) {
      return(list(op = "opaque", node = id))
    }
    if (any(is_function_token(tokens))) {
      return(list(
        op = "function", node = id, definition = definition_keys[[as.character(id)]],
        syntax = utils::removeSource(value),
        parameters = lapply(as.list(value[[2L]]), compile_path_operand),
        body = lapply(children[expressions[children]], compile)
      ))
    }
    if (any(tokens %in% c("LEFT_ASSIGN", "RIGHT_ASSIGN", "EQ_ASSIGN"))) {
      inner <- children[expressions[children]]
      target <- value[[2L]]
      if (length(inner) != 2L || !is.symbol(target) ||
          as.character(value[[1L]]) %in% c("<<-", "->>")) {
        return(list(op = "opaque", node = id))
      }
      rhs <- if ("RIGHT_ASSIGN" %in% tokens) inner[[1L]] else inner[[2L]]
      return(list(op = "assign", node = id, name = as.character(target), value = compile(rhs)))
    }
    if ("'{'" %in% tokens || "IF" %in% tokens) {
      return(list(
        op = if ("IF" %in% tokens) "branch" else "block", node = id,
        children = lapply(children[expressions[children]], compile)
      ))
    }
    call <- tree$calls[[as.character(id)]]
    magrittr <- FALSE
    if ("PIPE" %in% tokens || "SPECIAL" %in% tokens) {
      right <- utils::tail(data$id[children[expressions[children]]], 1L)
      pipe <- tree$pipe_calls[[as.character(right)]]
      if (identical(pipe$parent, id)) {
        id <- right
        call <- pipe$identity
        magrittr <- "SPECIAL" %in% tokens
        value <- pipe$display
        tokens <- setdiff(tokens, c("PIPE", "SPECIAL"))
      }
    }
    if (any(tokens %in% c("FOR", "WHILE", "REPEAT", "PIPE", "SPECIAL"))) {
      return(list(
        op = "opaque", node = id, children = lapply(children[expressions[children]], compile)
      ))
    }
    operand <- compile_path_operand(value)
    if (magrittr) operand$magrittr <- TRUE
    if (!is.null(call)) {
      rule <- lookup_io_rule(rule_index, call)
      io_id <- unname(io_ids[as.character(id)])
      selected <- if (!is.null(rule)) path_argument(value, rule)
      if (!is.null(tree$launch) && !is.na(io_id) && identical(rule$resource, "code")) {
        # A declared working directory takes precedence over the project root.
        path <- finish_path_result(io[[match(io_id, io_ids)]]$path)
        selected <- if (!is.null(path$anchored_path) && !length(path$unresolved)) {
          list(expr = path$anchored_path)
        }
      }
      if (!is.null(rule$paths)) selected <- NULL
      return(list(
        op = if (!is.na(io_id) && !is.null(rule) && rule$resource == "code") "source" else "call",
        node = id, location = tree$location(id), operand = operand,
        text = if (is.na(io_id)) tree$text(id),
        io_id = if (!is.na(io_id)) io_id,
        file_or_command = isTRUE(selected$file_or_command),
        path = if (!is.null(selected) && is.null(selected$reason)) compile_path_operand(selected$expr)
      ))
    }
    list(op = "value", node = id, operand = operand)
  }
  lapply(which(expressions & data$parent == 0L), compile)
}
