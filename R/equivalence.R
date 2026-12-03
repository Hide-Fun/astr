# Binding candidates are assigned slots in syntax order. A slot is used for a
# reference only when the binding is present along every path to that use.
equivalence_locals <- function(expr) {
  if (missing(expr) || !is.call(expr)) return(character())
  head <- expr[[1L]]
  if (identical(head, quote(`function`))) return(character())
  local <- if (is.symbol(head) && as.character(head) %in% c("<-", "=", "for")) expr[[2L]]
  unique(c(
    if (is.symbol(local)) as.character(local),
    unlist(lapply(as.list(expr)[-1L], equivalence_locals), use.names = FALSE)
  ))
}

equivalence_levels_checked <- function(levels) {
  available <- c("L0", "L1", "L2")
  if (!is.character(levels) || anyNA(levels) || any(!levels %in% available)) {
    stop("equivalence_levels must contain only L0, L1, or L2.", call. = FALSE)
  }
  available[available %in% levels]
}

equivalence_cli_levels <- function(value) {
  if (is.null(value)) return(character())
  if (!grepl("^L[012](,L[012])*$", value)) {
    stop("--equivalence requires a comma-separated list of L0, L1 or L2.", call. = FALSE)
  }
  strsplit(value, ",", fixed = TRUE)[[1L]]
}

equivalence_tokens <- function(tree, definitions, levels) {
  data <- tree$data
  expr_rows <- data$token %in% c("expr", "expr_or_assign_or_help")
  row_by_id <- integer(max(data$id))
  row_by_id[data$id] <- seq_len(nrow(data))
  children <- function(row) tree$children(data$id[[row]])
  ast <- function(row) tree$ast(data$id[[row]])
  expressions <- function(rows) rows[expr_rows[rows]]
  terminals <- function(row) {
    if (data$terminal[[row]]) return(row)
    unlist(lapply(children(row), terminals), use.names = FALSE)
  }
  token_text <- data$text
  long_strings <- which(data$token == "STR_CONST" & startsWith(token_text, "["))
  token_text[long_strings] <- utils::getParseText(data, data$id[long_strings])
  dynamic <- c(
    "assign", "get", "mget", "get0", "exists", "rm", "remove", "ls", "objects",
    "eval", "evalq", "parse", "substitute", "bquote", "quote", "expression", "alist",
    "source", "sys.source", "load", "attach", "detach", "with", "within", "subset",
    "transform", "local", "do.call", "match.fun", "delayedAssign", "makeActiveBinding",
    "parent.frame", "sys.frame", "environment", "parent.env", "as.environment",
    "UseMethod", "NextMethod", "missing", "match.call"
  )
  scope_candidates <- function(row) {
    value <- ast(row)
    if (!is.call(value) || !identical(value[[1L]], quote(`function`))) return(character())
    default_locals <- unlist(lapply(as.list(value[[2L]]), equivalence_locals), use.names = FALSE)
    unique(c(names(value[[2L]]), default_locals, equivalence_locals(value[[3L]])))
  }
  changes_environment <- function(value) {
    if (missing(value) || !is.call(value) || identical(value[[1L]], quote(`function`))) return(FALSE)
    name <- call_identity(value[[1L]])$name
    isTRUE(name %in% c(dynamic, "<<-", "->>")) ||
      any(vapply(as.list(value)[-1L], changes_environment, logical(1)))
  }
  parent_bindings <- function(row) {
    captured <- integer()
    uncertain <- seen <- character()
    offset <- 0L
    parent <- data$parent[[row]]
    while (parent > 0L) {
      parent_row <- row_by_id[[parent]]
      if (any(is_function_token(data$token[children(parent_row)]))) {
        locals <- scope_candidates(parent_row)
        value <- ast(parent_row)
        if (!is.call(value) || changes_environment(value[[3L]]) ||
            any(vapply(as.list(value[[2L]]), changes_environment, logical(1)))) {
          return(list(reason = "enclosing_environment_unresolved"))
        }
        if (length(locals)) {
          params <- setdiff(names(value[[2L]]), "...")
          slots <- stats::setNames(-(offset + seq_along(params)), params)
          captured <- c(captured, slots[!params %in% seen])
          uncertain <- union(uncertain, setdiff(locals, c(seen, params, "...")))
          seen <- union(seen, locals)
          offset <- offset + length(params)
        }
      }
      parent <- data$parent[[parent_row]]
    }
    list(slots = integer(), captured = captured, uncertain = uncertain)
  }

  normalize <- function(root, rows, parent_frame) {
    if (!is.null(parent_frame$reason)) return(parent_frame)
    slots <- new.env(parent = emptyenv())
    reason <- NULL
    next_slot <- 0L
    unresolved <- function(code) {
      if (is.null(reason)) reason <<- code
    }
    mark <- function(row, slot) {
      if (length(row) != 1L || length(slot) != 1L || is.na(slot)) {
        unresolved("binding_token_unresolved")
      } else {
        assign(as.character(row), slot, slots)
      }
    }
    resolve <- function(name, token, frame, bound) {
      if (name %in% bound) {
        mark(token, frame$slots[[name]])
      } else if (name %in% names(frame$slots) || name %in% frame$uncertain) {
        unresolved("binding_reference_unresolved")
      } else if (name %in% names(frame$captured)) {
        mark(token, frame$captured[[name]])
      }
    }
    walk_many <- function(rows, frame, bound) {
      for (row in rows) bound <- walk(row, frame, bound)
      bound
    }
    walk <- function(row, frame, bound) {
      if (!is.null(reason)) return(bound)
      id <- data$id[[row]]
      if (!tree$has_ast(id)) {
        unresolved("syntax_alignment_unresolved")
        return(bound)
      }
      value <- ast(row)
      tokens <- children(row)
      inner <- expressions(tokens)
      if (is.symbol(value)) {
        name <- as.character(value)
        if (length(tokens) == 1L && data$token[tokens] %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL")) {
          resolve(name, tokens, frame, bound)
        }
        return(bound)
      }
      if (!is.call(value)) return(bound)
      head <- value[[1L]]
      name <- call_identity(head)$name
      if (is.null(name)) {
        unresolved("dynamic_callee")
        return(bound)
      }
      if (name == "function" && any(is_function_token(data$token[tokens]))) {
        locals <- setdiff(scope_candidates(row), "...")
        start <- next_slot
        next_slot <<- next_slot + length(locals)
        params <- setdiff(names(value[[2L]]), "...")
        captured <- c(frame$slots[bound], frame$captured[!names(frame$captured) %in% names(frame$slots)])
        nested <- list(
          slots = stats::setNames(start + seq_along(locals), locals),
          captured = captured,
          uncertain = union(setdiff(frame$uncertain, bound), setdiff(names(frame$slots), bound))
        )
        formal_rows <- tokens[data$token[tokens] == "SYMBOL_FORMALS"]
        for (i in which(names(value[[2L]]) != "...")) {
          mark(formal_rows[i], nested$slots[[names(value[[2L]])[[i]]]])
        }
        if (length(inner) > 1L) {
          for (default in utils::head(inner, -1L)) {
            if (!identical(walk(default, nested, params), params)) {
              unresolved("default_binding_order_unresolved")
            }
          }
        }
        walk(utils::tail(inner, 1L), nested, params)
        return(bound)
      }
      if (name %in% dynamic || name %in% c("<<-", "->>", "~") ||
          any(data$token[tokens] == "SPECIAL")) {
        unresolved("dynamic_binding_syntax")
        return(bound)
      }
      if (name %in% c("<-", "=")) {
        if (length(inner) != 2L) {
          unresolved("assignment_syntax_unresolved")
          return(bound)
        }
        target <- if ("RIGHT_ASSIGN" %in% data$token[tokens]) 2L else 1L
        lhs <- ast(inner[[target]])
        if (!is.symbol(lhs)) {
          unresolved("replacement_binding_unresolved")
          return(bound)
        }
        bound <- walk(inner[[3L - target]], frame, bound)
        variable <- as.character(lhs)
        if (variable %in% names(frame$slots)) {
          mark(children(inner[[target]]), frame$slots[[variable]])
          bound <- union(bound, variable)
        }
        return(bound)
      }
      if (name %in% c("{", "(")) return(walk_many(inner, frame, bound))
      if (name == "if") {
        if (!"IF" %in% data$token[tokens]) {
          unresolved("conditional_syntax_unresolved")
          return(bound)
        }
        bound <- walk(inner[[1L]], frame, bound)
        yes <- walk(inner[[2L]], frame, bound)
        no <- if (length(inner) == 3L) walk(inner[[3L]], frame, bound) else bound
        return(intersect(yes, no))
      }
      if (name == "for") {
        if (!"FOR" %in% data$token[tokens]) {
          unresolved("loop_syntax_unresolved")
          return(bound)
        }
        header <- children(tokens[data$token[tokens] == "forcond"])
        bound <- walk(expressions(header)[[1L]], frame, bound)
        variable <- as.character(value[[2L]])
        body_bound <- bound
        if (variable %in% names(frame$slots)) {
          mark(header[data$token[header] == "SYMBOL"], frame$slots[[variable]])
          body_bound <- union(bound, variable)
        }
        walk(inner[[1L]], frame, body_bound)
        return(bound)
      }
      if (name %in% c("while", "repeat")) {
        walk_many(inner, frame, bound)
        return(bound)
      }
      for (child in inner) {
        if (!identical(walk(child, frame, bound), bound)) {
          unresolved("argument_binding_order_unresolved")
        }
      }
      bound
    }
    walk(root, parent_frame, character())
    if (!is.null(reason)) return(list(reason = reason))

    positions <- as.character(rows)
    renamed <- mget(positions, slots, ifnotfound = list(0L), inherits = FALSE)
    alpha <- unlist(renamed, use.names = FALSE)
    text <- token_text[rows]
    text[alpha != 0L] <- ""
    signatures <- list()
    if ("L1" %in% levels) signatures$L1 <- key_components(as.list(text), as.list(alpha))
    if (!"L2" %in% levels) return(signatures)
    types <- rep("", length(rows))
    literals <- which(data$token[rows] %in% c("STR_CONST", "NUM_CONST"))
    for (i in literals) {
      literal <- ast(row_by_id[[data$parent[[rows[[i]]]]]])
      if (!is.atomic(literal) || length(literal) != 1L) next
      if (is.na(literal) || ((is.numeric(literal) || is.complex(literal)) && !is.finite(literal))) {
        types[[i]] <- paste(typeof(literal), if (is.nan(literal)) "NaN" else
          if (is.na(literal)) "NA" else "Inf", sep = ":")
      } else {
        types[[i]] <- typeof(literal)
      }
      text[[i]] <- ""
    }
    signatures$L2 <- key_components(as.list(text), as.list(alpha), as.list(types))
    signatures
  }

  entity <- function(row, kind, key, name = NULL) {
    rows <- terminals(row)
    l0 <- if (kind == "block" || "L0" %in% levels) key_components(as.list(token_text[rows]))
    signatures <- if ("L0" %in% levels) list(L0 = l0) else list()
    if (any(c("L1", "L2") %in% levels)) {
      signatures <- c(signatures, normalize(row, rows, parent_bindings(row)))
    }
    if (kind == "block") {
      group <- key_components("block", script_key(tree$script), l0)
      if (nchar(group, type = "bytes") > 10000L) {
        group <- key_components("block", script_key(tree$script), astr_hash(group)[[1L]])
      }
      key <- key_components(group, number_key(block_keys, group))
    }
    list(
      key = key, kind = kind, script = tree$script, name = name,
      location = tree$location(data$id[[row]]), token_count = length(rows),
      signatures = signatures
    )
  }
  functions <- lapply(definitions, function(definition) {
    entity(row_by_id[[definition$node]], "function", definition$key, definition$name)
  })
  roots <- which(expr_rows & data$parent == 0L)
  block_keys <- new.env(parent = emptyenv())
  blocks <- lapply(roots, entity, kind = "block", key = "")
  c(functions, blocks)
}

join_equivalence <- function(summaries, minimum, forbidden, levels) {
  entities <- unlist(lapply(summaries, `[[`, "equivalence"), recursive = FALSE, use.names = FALSE)
  entities <- Filter(function(entity) entity$kind == "function" || entity$token_count >= minimum, entities)
  member <- function(entity) entity[setdiff(names(entity), "signatures")]
  excluded <- list()
  for (entity in entities) {
    if (!is.null(entity$signatures$reason)) {
      excluded[[length(excluded) + 1L]] <- list(
        member = member(entity), levels = as.list(intersect(levels, c("L1", "L2"))),
        reason = entity$signatures$reason
      )
    }
  }
  classes <- findings <- evaluations <- list()
  for (level in levels) {
    supported <- Filter(function(entity) !is.null(entity$signatures[[level]]), entities)
    group_keys <- vapply(supported, function(entity) {
      key_components(entity$kind, entity$signatures[[level]])
    }, "")
    groups <- Filter(function(indices) length(indices) > 1L,
                     split(seq_along(supported), group_keys))
    for (indices in unname(groups[sort_keys(names(groups))])) {
      members <- lapply(supported[indices], member)
      kind <- members[[1L]]$kind
      keys <- vapply(members, `[[`, "", "key")
      class_key <- key_components(level, kind, as.list(sort_keys(keys)))
      classes[[length(classes) + 1L]] <- list(
        key = class_key, level = level, kind = kind, members = members
      )
      if (level %in% forbidden) {
        key <- finding_key("forbidden_equivalence", class_key)
        findings[[length(findings) + 1L]] <- c(list(
          id = paste0("equivalence-finding:", length(findings) + 1L),
          code = "forbidden_equivalence", key = key, severity = "warning",
          message = paste("The project policy forbids structural equivalence at", level),
          equivalence_key = class_key,
          scripts = as.list(sort_keys(vapply(members, `[[`, "", "script"))),
          definition_keys = if (kind == "function") as.list(keys) else list(),
          io_ids = list(), access_ids = list(), file_ids = list(), dependency_ids = list(),
          cycle_ids = list()
        ), audit_determination("holds"))
        evaluations[[length(evaluations) + 1L]] <- c(
          list(code = "forbidden_equivalence", key = key), audit_determination("holds")
        )
      }
    }
  }
  list(classes = classes, excluded = excluded, findings = findings, evaluations = evaluations)
}
