known_value <- function(value) {
  list(kind = "constant", value = unname(value), reason = NULL)
}
unknown_value <- function(reason) {
  list(kind = "unknown", value = NULL, reason = reason)
}
function_value <- function(expr) {
  list(kind = "function", value = expr, reason = NULL)
}

path_functions <- function() {
  c(
    "c",
    "file.path",
    "basename",
    "dirname",
    "file.exists",
    "dir.exists",
    "paste",
    "paste0",
    "as.character",
    "is.null",
    "sprintf",
    ":",
    "seq_len",
    "+",
    "-",
    "==",
    "!=",
    "<",
    ">",
    "<=",
    ">=",
    "!",
    "&",
    "|",
    "&&",
    "||"
  )
}

path_function_name <- function(identity, env, shadows) {
  name <- identity$name
  if (is.null(name)) return(NULL)
  if (is.null(identity$package)) {
    if (name %in% path_functions() && !name %in% c(names(env), shadows)) return(name)
  } else if (identity$package == "base") {
    if (name %in% path_functions()) return(name)
  } else {
    qualified <- paste(identity$package, name, sep = "::")
    if (qualified %in% c("fs::path", "here::here", "glue::glue", "tools::file_path_sans_ext")) {
      return(qualified)
    }
  }
  NULL
}

is_path_function <- function(identity, env, shadows) {
  !is.null(path_function_name(identity, env, shadows))
}

# Only classless atomic values reach these trusted base functions. Inspected
# language objects are interpreted below, never passed to eval() or do.call().
evaluate_value <- function(
  expr,
  env,
  shadows,
  limit,
  depth = 0L,
  globals = env,
  budget = NULL
) {
  if (is.null(budget)) {
    budget <- new.env(parent = emptyenv())
    budget$remaining <- limit
  }
  if (budget$remaining <= 0L) {
    return(unknown_value("expansion_limit"))
  }
  budget$remaining <- budget$remaining - 1L
  if (missing(expr) || identical(expr, quote(expr = ))) {
    return(unknown_value("missing_value"))
  }
  if (depth >= min(limit, 50L)) {
    return(unknown_value("expansion_limit"))
  }
  if (is.null(expr) || is.atomic(expr)) {
    if (
      length(expr) > limit ||
        (is.character(expr) &&
          sum(nchar(expr, type = "bytes"), na.rm = TRUE) > 1048576)
    ) {
      return(unknown_value("expansion_limit"))
    }
    return(known_value(expr))
  }
  if (is.symbol(expr)) {
    value <- env[[as.character(expr)]]
    if (!is.null(budget$launch) && (is.null(value) || value$kind == "unknown")) {
      value <- budget$launch$bindings[[as.character(expr)]] %or% value
    }
    return(if (is.null(value)) unknown_value("unbound_symbol") else value)
  }
  if (!is.call(expr)) {
    return(unknown_value("unsupported_path_expression"))
  }
  identity <- call_identity(expr[[1L]])
  name <- identity$name
  recur <- function(x, frame = env) {
    evaluate_value(x, frame, shadows, limit, depth + 1L, globals, budget)
  }
  if (!is.null(budget$launch)) {
    declared <- launch_value(expr, identity, budget$launch, recur, limit, env, shadows)
    if (!is.null(declared)) return(declared)
  }
  if (identical(name, "%>%") &&
      is_magrittr_value_pipe(expr, c(names(env), shadows))) {
    rhs <- magrittr_rhs(expr[[3L]], expr[[2L]])
    if (!is.null(rhs) && is_path_function(call_identity(rhs[[1L]]), env, shadows)) {
      return(recur(rhs))
    }
  }
  if (identical(name, "(") && length(expr) == 2L) {
    return(recur(expr[[2L]]))
  }
  if (identical(name, "function")) {
    return(function_value(expr))
  }
  if (identical(name, "if")) {
    test <- recur(expr[[2L]])
    if (
      test$kind != "constant" ||
        length(test$value) != 1L ||
        !is.logical(test$value) ||
        is.na(test$value)
    ) {
      return(unknown_value("condition_unresolved"))
    }
    if (test$value) {
      return(recur(expr[[3L]]))
    }
    return(if (length(expr) == 4L) recur(expr[[4L]]) else known_value(NULL))
  }
  bound <- if (is.null(name)) NULL else env[[name]]
  if (
    is.null(identity$package) && !is.null(bound) && bound$kind == "function"
  ) {
    return(evaluate_helper(
      expr,
      bound$value,
      env,
      globals,
      shadows,
      limit,
      depth + 1L,
      budget
    ))
  }
  if (!is_path_function(identity, env, shadows)) {
    return(unknown_value(
      if (!is.null(name) && name %in% c(names(env), shadows)) {
        "shadowed_path_function"
      } else {
        "unsupported_path_expression"
      }
    ))
  }
  args <- as.list(expr)[-1L]
  values <- lapply(args, recur)
  apply_path_values(path_function_name(identity, env, shadows), values, limit, env)
}

apply_path_values <- function(name, values, limit, env = list()) {
  if (name %in% c("file.exists", "dir.exists")) {
    return(unknown_value("filesystem_state_unresolved"))
  }
  unknown <- which(vapply(values, function(x) x$kind != "constant", logical(1)))
  if (length(unknown)) {
    return(unknown_value(
      values[[unknown[[1L]]]]$reason %or% "non_atomic_value"
    ))
  }
  inputs <- lapply(values, `[[`, "value")
  bytes <- sum(vapply(
    inputs,
    function(x) {
      if (is.character(x)) {
        sum(nchar(x, type = "bytes"), na.rm = TRUE)
      } else {
        64 * length(x)
      }
    },
    0
  ))
  if (bytes * max(c(1L, lengths(inputs))) > 1048576) {
    return(unknown_value("expansion_limit"))
  }
  project <- which(vapply(values, function(x) isTRUE(x$project_path), logical(1)))
  if (length(project) && !(identical(project, 1L) &&
      name %in% c("file.path", "fs::path", "as.character"))) {
    return(unknown_value("project_path_expression_unresolved"))
  }
  if (name == "sprintf" && (!length(inputs) || !safe_format_string(inputs))) {
    return(unknown_value("format_unresolved"))
  }
  if (name == "glue::glue") return(glue_path_value(inputs, env, limit))
  if (name == "here::here") {
    if (!all(vapply(inputs, function(x) {
      is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x) &&
        !grepl("^[/~]|^[A-Za-z]:|^\\\\", x)
    }, logical(1)))) return(unknown_value("project_path_expression_unresolved"))
    result <- known_value(if (length(inputs)) do.call(file.path, unname(inputs)) else ".")
    result$project_path <- TRUE
    return(result)
  }
  if (name == "seq_len") {
    if (
      length(inputs) != 1L ||
        !is.numeric(inputs[[1L]]) ||
        length(inputs[[1L]]) != 1L ||
        !is.finite(inputs[[1L]]) ||
        inputs[[1L]] < 0
    ) {
      return(unknown_value("invalid_path_expression"))
    }
    if (inputs[[1L]] > limit) return(unknown_value("expansion_limit"))
  }
  if (name == ":") {
    if (
      length(inputs) != 2L ||
        any(lengths(inputs) != 1L) ||
        !all(vapply(inputs, is.numeric, logical(1))) ||
        !all(is.finite(unlist(inputs)))
    ) {
      return(unknown_value("invalid_path_expression"))
    }
    if (abs(inputs[[1L]] - inputs[[2L]]) + 1 > limit) {
      return(unknown_value("expansion_limit"))
    }
  }
  if (name == "c" && sum(lengths(inputs)) > limit) {
    return(unknown_value("expansion_limit"))
  }
  result <- tryCatch(
    withCallingHandlers(
      switch(name,
        "fs::path" = fs_path_value(inputs),
        "tools::file_path_sans_ext" = do.call(tools::file_path_sans_ext, inputs),
        do.call(getExportedValue("base", name), inputs)
      ),
      warning = function(w) stop(conditionMessage(w), call. = FALSE)
    ),
    error = base::identity
  )
  if (
    inherits(result, "error") || (name == "fs::path" && is.null(result)) ||
      (!is.null(result) && !is.atomic(result)) ||
      is.object(result)
  ) {
    return(unknown_value("invalid_path_expression"))
  }
  if (
    length(result) > limit ||
      (is.character(result) &&
        sum(nchar(result, type = "bytes"), na.rm = TRUE) > 1048576)
  ) {
    return(unknown_value("expansion_limit"))
  }
  answer <- known_value(result)
  if (length(project)) answer$project_path <- TRUE
  answer
}

`%or%` <- function(x, alternative) if (is.null(x)) alternative else x

evaluate_helper <- function(
  call,
  definition,
  caller,
  globals,
  shadows,
  limit,
  depth,
  budget
) {
  if (depth >= min(limit, 50L)) {
    return(unknown_value("expansion_limit"))
  }
  defaults <- as.list(definition[[2L]])
  parameters <- names(defaults)
  if ("..." %in% parameters) {
    return(unknown_value("helper_arguments_unresolved"))
  }
  args <- as.list(call)[-1L]
  tags <- names(args) %or% rep("", length(args))
  if (
    anyDuplicated(tags[nzchar(tags)]) ||
      any(!tags[nzchar(tags)] %in% parameters) ||
      any(vapply(
        args,
        function(x) {
          missing(x) || identical(x, quote(expr = )) || identical(x, quote(...))
        },
        logical(1)
      ))
  ) {
    return(unknown_value("helper_arguments_unresolved"))
  }
  remaining <- setdiff(parameters, tags[nzchar(tags)])
  if (sum(!nzchar(tags)) > length(remaining)) {
    return(unknown_value("helper_arguments_unresolved"))
  }
  tags[!nzchar(tags)] <- utils::head(remaining, sum(!nzchar(tags)))
  frame <- globals
  for (parameter in parameters) {
    frame[[parameter]] <- unknown_value("missing_value")
  }
  for (i in seq_along(args)) {
    frame[[tags[[i]]]] <- evaluate_value(
      args[[i]],
      caller,
      shadows,
      limit,
      depth + 1L,
      globals,
      budget
    )
  }
  for (parameter in setdiff(parameters, tags)) {
    frame[[parameter]] <- evaluate_value(
      defaults[[parameter]],
      frame,
      shadows,
      limit,
      depth + 1L,
      globals,
      budget
    )
  }
  body <- definition[[3L]]
  statements <- if (is.call(body) && identical(body[[1L]], as.name("{"))) {
    as.list(body)[-1L]
  } else {
    list(body)
  }
  result <- known_value(NULL)
  for (statement in statements) {
    name <- if (is.call(statement) && is.symbol(statement[[1L]])) {
      as.character(statement[[1L]])
    } else {
      ""
    }
    if (name %in% c("<-", "=") && is.symbol(statement[[2L]])) {
      result <- evaluate_value(
        statement[[3L]],
        frame,
        shadows,
        limit,
        depth + 1L,
        globals,
        budget
      )
      if (result$kind != "constant") {
        return(unknown_value(result$reason %or% "unsupported_helper_body"))
      }
      frame[[as.character(statement[[2L]])]] <- result
    } else {
      if (name == "return") {
        if (length(statement) != 2L) {
          return(unknown_value("unsupported_helper_body"))
        }
        statement <- statement[[2L]]
      }
      result <- evaluate_value(
        statement,
        frame,
        shadows,
        limit,
        depth + 1L,
        globals,
        budget
      )
      if (result$kind != "constant") {
        return(unknown_value(result$reason %or% "unsupported_helper_body"))
      }
      if (name == "return") return(result)
    }
  }
  result
}
