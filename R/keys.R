# Hash a batch of UTF-8 strings, raw byte vectors or existing files in input order.
astr_hash <- function(values, files = FALSE) {
  if (!length(values)) {
    return(character())
  }
  paths <- values
  if (!files) {
    # R versions supporting the bytes argument do not need scratch files.
    md5 <- tools::md5sum
    if ("bytes" %in% names(formals(md5))) {
      return(vapply(values, function(value) {
        if (!is.raw(value)) value <- charToRaw(enc2utf8(value))
        md5(bytes = value)
      }, "", USE.NAMES = FALSE))
    }
    directory <- tempfile("astr-hash-")
    if (!dir.create(directory, mode = "0700")) {
      stop("Could not create the temporary hash directory.", call. = FALSE)
    }
    on.exit(unlink(directory, recursive = TRUE), add = TRUE)
    paths <- file.path(directory, seq_along(values))
    for (i in seq_along(values)) {
      value <- values[[i]]
      if (!is.raw(value)) value <- charToRaw(enc2utf8(value))
      writeBin(value, paths[[i]])
    }
  }
  unname(tools::md5sum(paths))
}

# JSON arrays preserve component boundaries, including names containing slashes
# or separator characters. Scope components also distinguish repeated parents.
key_components <- function(...) {
  yyjsonr::write_json_str(list(...), auto_unbox = TRUE)
}

script_key <- function(path) stringi::stri_trans_nfc(enc2utf8(path))

number_key <- function(counts, group) {
  ordinal <- get0(group, counts, inherits = FALSE, ifnotfound = 0L) + 1L
  assign(group, ordinal, counts)
  ordinal
}

script_identities <- function(tree, io, io_nodes, rule_index) {
  data <- tree$data
  row_by_id <- tree$row_by_id
  is_expression <- data$token %in% c("expr", "expr_or_assign_or_help")
  counts <- new.env(parent = emptyenv())
  scopes <- new.env(parent = emptyenv())
  script <- script_key(tree$script)

  # Compute each expression's normalized children only when used by a key.
  # Terminals retain their spelling, including spaces inside string literals.
  token_text <- tree$token_text
  normalized <- new.env(parent = emptyenv())
  normalize <- function(row) {
    id <- as.character(data$id[[row]])
    if (data$terminal[[row]]) {
      return(token_text[[row]])
    }
    cached <- get0(id, normalized, inherits = FALSE)
    if (!is.null(cached)) {
      return(cached)
    }
    rows <- tree$children(data$id[[row]])
    parts <- lapply(rows, normalize)
    if (!is.null(tree$calls[[id]]) && length(rows) >= 3L) {
      rule <- lookup_io_rule(rule_index, tree$calls[[id]])
      matched <- if (!is.null(rule)) match_io_arguments(tree$ast(as.integer(id)), rule) else NULL
      values <- rows[-1L]
      values <- values[is_expression[values]]
      if (!is.null(matched) && length(values) == length(matched$args)) {
        index <- match(matched$names, rule$formals)
        known <- which(!is.na(index))
        sorted <- c(known[order(index[known])], which(is.na(index)))
        parts <- list(parts[[1L]], lapply(sorted, function(i) {
          list(matched$names[[i]], normalize(values[[i]]))
        }))
      }
    }
    assign(id, parts, normalized)
    parts
  }

  scope_for <- function(parent) {
    while (parent > 0L) {
      scope <- get0(as.character(parent), scopes, inherits = FALSE)
      if (!is.null(scope)) {
        return(scope)
      }
      parent <- data$parent[[row_by_id[[parent]]]]
    }
    list()
  }

  definitions <- lapply(which(is_function_token(data$token)), function(token) {
    id <- data$parent[[token]]
    row <- row_by_id[[id]]
    parent <- data$parent[[row]]
    scope <- scope_for(parent)
    siblings <- tree$children(parent)
    assignment <- data$token[siblings]
    expressions <- siblings[is_expression[siblings]]
    name <- NULL
    if (length(expressions) == 2L) {
      right <- "RIGHT_ASSIGN" %in% assignment
      rhs <- if (right) 1L else 2L
      if (expressions[[rhs]] == row &&
          any(assignment %in% c("LEFT_ASSIGN", "RIGHT_ASSIGN", "EQ_ASSIGN"))) {
        target_id <- data$id[[expressions[[3L - rhs]]]]
        target <- tree$ast(target_id)
        if (tree$has_ast(target_id) && is.symbol(target)) {
          name <- as.character(target)
        }
      }
    }
    parent_call <- tree$calls[[as.character(parent)]]
    if (is.null(name) && !is.null(parent_call) && identical(parent_call$name, "assign") &&
        (!is.null(parent_call$package) || !parent_call$name %in% tree$shadows)) {
      assignment_info <- literal_assign(tree$ast(parent))
      if (!is.null(assignment_info) && identical(assignment_info$value, tree$ast(id))) {
        name <- assignment_info$name
      }
    }
    owner <- if (length(scope)) {
      ancestor <- data$parent[[row]]
      while (is.null(get0(as.character(ancestor), scopes, inherits = FALSE))) {
        ancestor <- data$parent[[row_by_id[[ancestor]]]]
      }
      ancestor
    }
    # The anonymous marker is an array so a quoted name with the same spelling
    # remains a distinct symbol and has its own occurrence counter.
    key_name <- if (is.null(name)) list("<anonymous>") else name
    group <- key_components("definition", script, scope, key_name)
    ordinal <- number_key(counts, group)
    assign(as.character(id), c(scope, list(list(key_name, ordinal))), scopes)
    list(
      key = key_components(group, ordinal),
      identity_group = group,
      script = tree$script,
      name = name,
      node = id,
      owner = owner,
      location = tree$location(id),
      content = key_components(normalize(row))
    )
  })

  for (i in seq_along(io)) {
    node <- io_nodes[[i]]
    row <- row_by_id[[node]]
    record <- io[[i]]
    rows <- tree$children(node)[-1L]
    values <- rows[is_expression[rows]]
    call <- tree$ast(node)
    rule <- get(record$rule, rule_index$qualified, inherits = FALSE)
    matched <- match_io_arguments(call, rule)
    path <- NULL
    if (!is.null(matched) && length(values) == length(matched$args)) {
      fields <- io_path_fields(rule)
      index <- match(fields, matched$names)
      selected <- which(!is.na(index))
      if (length(fields) == 1L && length(selected)) {
        path <- normalize(values[[index]])
      } else if (length(selected)) {
        path <- lapply(selected, function(position) {
          list(fields[[position]], normalize(values[[index[[position]]]]))
        })
      }
    }
    pipe <- tree$pipe_calls[[as.character(node)]]
    content_row <- row
    if (!is.null(pipe)) {
      content_row <- row_by_id[[pipe$parent]]
      selected <- path_argument(pipe$display, rule)
      path <- if (is.null(selected$reason)) compile_path_operand(selected$expr)
    }
    io[[i]]$identity <- list(
      scope = scope_for(data$parent[[row]]),
      path = key_components(path),
      content = key_components(normalize(content_row))
    )
  }
  list(definitions = definitions, io = io)
}

hash_static_identities <- function(definitions, io) {
  io_identity <- lapply(io, `[[`, "identity")
  contents <- c(
    lapply(definitions, `[[`, "content"),
    lapply(io_identity, `[[`, "content"),
    lapply(io_identity, `[[`, "path")
  )
  unique_contents <- unique(unlist(contents, use.names = FALSE))
  hashes <- astr_hash(as.list(unique_contents))[match(contents, unique_contents)]
  for (i in seq_along(definitions)) {
    definitions[[i]]$content_hash <- hashes[[i]]
    definitions[[i]]$content <- NULL
  }
  for (i in seq_along(io)) {
    io[[i]]$identity <- list(
      scope = io_identity[[i]]$scope,
      path_hash = hashes[[length(definitions) + length(io) + i]]
    )
    io[[i]]$content_hash <- hashes[[length(definitions) + i]]
  }
  list(definitions = definitions, io = io)
}

finalize_static_identities <- function(io) {
  counts <- new.env(parent = emptyenv())
  for (i in seq_along(io)) {
    identity <- io[[i]]$identity
    group <- key_components(
      "io", script_key(io[[i]]$script), identity$scope, io[[i]]$rule, io[[i]]$operation,
      identity$path_hash
    )
    io[[i]]$identity <- NULL
    io[[i]]$key <- key_components(group, number_key(counts, group))
    io[[i]]$identity_group <- group
  }
  io
}

file_key <- function(path, unresolved = FALSE) {
  if (unresolved) paste0("unresolved:", path) else path
}

finding_key <- function(code, entities) {
  key_components(code, as.list(sort(unique(enc2utf8(entities)), method = "radix")))
}

audit_determination <- function(value, kind = NULL, reason = NULL, pointer = NULL, input = "value") {
  result <- list(determination = value)
  if (identical(value, "undetermined")) {
    stopifnot(length(kind) == 1L, length(reason) == 1L, length(pointer) == 1L)
    result$blocking <- list(list(kind = kind, reason = reason))
    result$resolves_with <- list(input = input, pointer = pointer)
  }
  result
}
