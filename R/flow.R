invalidate_state <- function(state, reason) {
  value <- unknown_value(reason)
  if (length(state$env)) state$env[] <- list(value)
  state$cwd <- NULL
  state$value <- value
  state
}

magrittr_rhs <- function(rhs, input) {
  if (is.symbol(rhs)) return(call(as.character(rhs), input))
  if (!is.call(rhs)) return(NULL)
  if (!is.null(call_identity(rhs)$package)) return(as.call(list(rhs, input)))
  args <- as.list(rhs)[-1L]
  dots <- which(vapply(args, identical, logical(1), quote(.)))
  if (any(vapply(args, function(arg) {
    !missing(arg) && is.call(arg) && "." %in% all.names(arg)
  }, logical(1)))) return(NULL)
  if (!length(dots)) return(as.call(c(as.list(rhs)[1L], list(input), args)))
  args[dots] <- rep(list(input), length(dots))
  as.call(c(as.list(rhs)[1L], args))
}

is_magrittr_value_pipe <- function(expr, shadows) {
  if (!is.call(expr) || length(expr) != 3L ||
      !identical(expr[[1L]], quote(`%>%`)) || "%>%" %in% shadows) return(FALSE)
  input <- expr[[2L]]
  while (is.call(input) && length(input) == 3L &&
         identical(input[[1L]], quote(`%>%`))) input <- input[[2L]]
  !identical(input, quote(.))
}

# Branches and loop iterations revisit the same syntax with different
# values. Cache only the immutable part of a visit, never the state.
flow_node <- function(tree, id, key, rule_index) {
  rows <- tree$children(id)
  tokens <- tree$data$token[rows]
  exprs <- tree$data$id[rows[tokens %in% c("expr", "expr_or_assign_or_help")]]
  kind <- if (!tree$has_ast(id)) {
    "unaligned"
  } else if (any(tokens %in% c("PIPE", "SPECIAL"))) {
    "pipe"
  } else if (any(is_function_token(tokens))) {
    "definition"
  } else if (any(tokens %in% c("LEFT_ASSIGN", "RIGHT_ASSIGN", "EQ_ASSIGN"))) {
    "assignment"
  } else if ("IF" %in% tokens) {
    "if"
  } else if ("FOR" %in% tokens) {
    "for"
  } else if (any(tokens %in% c("WHILE", "REPEAT"))) {
    "loop"
  } else if ("'{'" %in% tokens || (length(tokens) && tokens[[1L]] == "'('")) {
    "block"
  } else "expression"
  call <- tree$calls[[key]]
  list(kind = kind, exprs = exprs, tokens = tokens, expression = tree$ast(id),
       forcond = if (kind == "for") tree$data$id[rows[tokens == "forcond"]],
       controls = if (kind == "for") tree$has_control(utils::tail(exprs, 1L)),
       call = call, rule = if (!is.null(call)) lookup_io_rule(rule_index, call))
}

analyze_flow <- function(tree, shadows, rule_index, limit) {
  nodes <- new.env(parent = emptyenv())
  records <- list()
  path_expressions <- list()
  pipe_calls <- list()
  diagnostics <- list()
  iterations <- 0L
  deferred_seen <- integer()
  diagnostic_visits <- new.env(parent = emptyenv())
  emitted <- 0
  add_diagnostic <- function(code, id, message) {
    key <- paste(id, code, sep = ":")
    if (identical(diagnostics[[key]]$message, message)) return(invisible(NULL))
    diagnostics[[key]] <<- diagnostic(
      code,
      tree$script,
      message,
      tree$location(id),
      tree$text(id)
    )
  }
  eval_in <- function(expr, state) {
    if (isTRUE(state$launch)) {
      budget <- new.env(parent = emptyenv())
      budget$remaining <- limit
      budget$launch <- tree$launch
      if (length(state$blocked_bindings)) {
        budget$launch$bindings[state$blocked_bindings] <- NULL
      }
      return(evaluate_value(expr, state$env, shadows, limit, budget = budget))
    }
    if (!missing(expr) && is.symbol(expr) && !identical(expr, quote(expr = ))) {
      return(state$env[[as.character(expr)]] %or% unknown_value("unbound_symbol"))
    }
    evaluate_value(expr, state$env, shadows, limit)
  }
  block_declarations <- function(states, targets, id) {
    if (!length(tree$launch$bindings)) return(states)
    conflicts <- intersect(names(tree$launch$bindings), targets)
    if (!length(conflicts)) return(states)
    lapply(states, function(state) {
      if (!isTRUE(state$launch)) return(state)
      add_diagnostic("launch_binding_conflict", id, "An assignment may replace a declared binding.")
      state$blocked_bindings <- union(state$blocked_bindings, conflicts)
      state
    })
  }
  children_expr <- function(id) {
    rows <- tree$children(id)
    tree$data$id[rows[
      tree$data$token[rows] %in% c("expr", "expr_or_assign_or_help")
    ]]
  }
  merge_states <- function(states, id) {
    if (length(states) < 2L) return(states)
    merged <- list()
    signatures <- list()
    layout <- names(states[[1L]]$env)
    aligned <- all(vapply(states, function(state) identical(names(state$env), layout), logical(1)))
    for (state in states) {
      signature <- state[c(
        "env",
        "cwd",
        "value",
        "reachability",
        "uncertainty",
        "blocked_bindings"
      )]
      if (!aligned && length(signature$env)) {
        signature$env <- signature$env[order(names(signature$env), method = "radix")]
      }
      same <- which(vapply(signatures, identical, logical(1), signature))
      if (!length(same)) {
        signatures[[length(signatures) + 1L]] <- signature
        merged[[length(merged) + 1L]] <- state
      } else {
        j <- same[[1L]]
        if (!identical(merged[[j]]$when, state$when)) {
          previous <- merged[[j]]$when
          n <- min(length(previous), length(state$when))
          shared <- 0L
          while (
            shared < n &&
              identical(previous[[shared + 1L]], state$when[[shared + 1L]])
          ) {
            shared <- shared + 1L
          }
          merged[[j]]$when <- c(
            utils::head(previous, shared),
            list(paste0(
              "equivalent states reconverged at ",
              tree$script,
              ":",
              tree$location(id)$line
            ))
          )
        }
      }
    }
    merged
  }
  state_limit <- function(states, id) {
    states <- merge_states(states, id)
    if (length(states) <= limit) {
      return(states)
    }
    add_diagnostic(
      "expansion_limit",
      id,
      "State expansion was bounded; remaining states are unresolved."
    )
    summary <- invalidate_state(states[[limit]], "expansion_limit")
    for (state in states) {
      if (length(state$blocked_bindings)) {
        summary$blocked_bindings <- union(summary$blocked_bindings, state$blocked_bindings)
      }
      for (name in names(state$env)) {
        summary$env[[name]] <- unknown_value("expansion_limit")
      }
    }
    summary$when <- list("additional alternatives omitted at expansion limit")
    summary$uncertainty <- unique(c(summary$uncertainty, "expansion_limit"))
    c(utils::head(states, limit - 1L), list(summary))
  }
  emit <- function(id, state, rule, arg, context, piped) {
    emitted <<- emitted + 1
    if (piped) {
      arg <- list(expr = NULL, reason = "pipe_unsupported")
    }
    value <- if (!is.null(rule$paths) && is.null(arg$reason)) {
      if (isTRUE(state$launch)) {
        launch_paths(arg$expr, rule, tree$launch, function(x) eval_in(x, state), limit)
      } else unknown_value("function_not_called")
    } else if (is.null(arg$reason)) {
      eval_in(arg$expr, state)
    } else {
      unknown_value(arg$reason)
    }
    if (isTRUE(arg$file_or_command) && value$kind == "constant" &&
        is.character(value$value) && length(value$value) == 1L &&
        !is.na(value$value) && grepl("[[:space:]]", value$value)) {
      value <- unknown_value(if (grepl("[\r\n]", value$value)) {
        "literal_data_not_file"
      } else "file_or_command_unresolved")
    }
    if (
      isTRUE(rule$literal_input) &&
        value$kind == "constant" &&
        is.character(value$value) &&
        any(grepl("[\r\n]", value$value))
    ) {
      value <- unknown_value("literal_data_not_file")
    }
    key <- as.character(id)
    if (is.null(records[[key]])) {
      location <- tree$location(id)
      path_expressions[[key]] <<- list(
        path = if ("display" %in% names(arg)) arg$display else arg$expr,
        destination = arg$destination_display %or% arg$destination
      )
      records[[key]] <<- list(
        id = paste(tree$script, location$line, location$column, id, sep = ":"),
        script = tree$script,
        call = tree$text(id),
        rule = paste(rule$package, rule$name, sep = "::"),
        operation = rule$operation,
        resource = rule$resource,
        location = location,
        context = as.list(unique(context)),
        evidence = "static",
        execution = "not_observed",
        binding = if (is.null(tree$calls[[key]]$package) &&
                      is.null(pipe_calls[[key]]$identity$package)) {
          "assumed_standard"
        } else {
          "namespace_qualified"
        },
        path = new_path_result(path_expressions[[key]]$path)
      )
    }
    record <- records[[key]]
    multi_path <- !is.null(rule$paths) || rule$resource == "search" ||
      rule$operation %in% c("delete", "copy", "move")
    add_values <- function(path, value) {
      if (multi_path && value$kind == "constant" && is.character(value$value)) {
        for (item in value$value) {
          path <- add_path_value(path, known_value(item), state, FALSE, limit)
        }
        path
      } else {
        add_path_value(path, value, state, rule$template, limit)
      }
    }
    record$path <- add_values(record$path, value)
    if (rule$operation %in% c("copy", "move")) {
      destination <- arg$destination
      target <- if (is.null(destination)) unknown_value("destination_unresolved") else
        eval_in(destination, state)
      record$destination <- add_values(
        record$destination %or% new_path_result(arg$destination_display %or% destination), target
      )
    }
    records[[key]] <<- record
  }
  walk_many <- function(ids, states, context, piped = FALSE) {
    for (id in ids) {
      states <- walk(id, states, context, piped)
    }
    states
  }
  scan_isolated <- function(
    ids,
    states,
    context,
    reason = NULL,
    reachability = NULL,
    piped = FALSE
  ) {
    if (!length(ids)) return(invisible(NULL))
    for (state in states) {
      if (!is.null(reason)) {
        # After invalidation only the names of the bindings survive. The
        # incoming branch history matters for I/O, never for a diagnostic.
        # Reuse a visit only when it emitted no I/O and spent no loop budget.
        key <- as.character(ids[[1L]])
        signature <- list(ids, names(state$env), context, reason, piped,
                          reachability %or% state$reachability, state$uncertainty,
                          iterations = iterations, blocked = state$blocked_bindings)
        if (identical(diagnostic_visits[[key]], signature)) next
        before <- emitted
        state <- invalidate_state(state, reason)
      }
      if (!is.null(reachability)) {
        state$reachability <- reachability
      }
      walk_many(ids, list(state), context, piped)
      if (!is.null(reason) && emitted == before && iterations == signature$iterations) {
        diagnostic_visits[[key]] <- signature
      }
    }
    invisible(NULL)
  }
  argument_effects <- function(expr, state, value = eval_in(expr, state)) {
    if (missing(expr) || !is.call(expr)) {
      return(FALSE)
    }
    identity <- call_identity(expr[[1L]])
    name <- identity$name
    if (isTRUE(state$launch) && identical(name, "commandArgs") && is.null(identity$package) &&
        !name %in% c(names(state$env), shadows) &&
        (length(expr) == 1L || (length(expr) == 2L && is.logical(expr[[2L]])))) return(FALSE)
    if (isTRUE(name %in% c("function", "quote", "expression"))) {
      return(FALSE)
    }
    if (
      isTRUE(
        name %in%
          c(
            "<-",
            "=",
            "<<-",
            "->",
            "->>",
            "source",
            "sys.source",
            "load",
            "setwd"
          )
      )
    ) {
      return(TRUE)
    }
    if (value$kind == "constant") {
      return(FALSE)
    }
    if (!is_path_function(identity, state$env, shadows)) {
      return(TRUE)
    }
    any(vapply(
      as.list(expr)[-1L],
      function(x) argument_effects(x, state),
      logical(1)
    ))
  }
  walk_pipe <- function(id, node, expression, states, context, piped) {
    exprs <- node$exprs
    tokens <- node$tokens
    if (!piped && "PIPE" %in% tokens && length(exprs) == 2L && is.call(expression)) {
      right <- exprs[[2L]]
      identity <- tree$calls[[as.character(right)]]
      if (!is.null(identity) &&
          (!is.null(lookup_io_rule(rule_index, identity)) ||
           is_path_function(identity, list(), shadows))) {
        # Use R's lowered call, preserving the original right-hand source site.
        # Argument analysis accounts for the left operand's lazy evaluation.
        details <- list(expression = expression, identity = identity,
                        parent = id, display = expression)
        pipe_calls[[as.character(right)]] <<- details
        scan_isolated(exprs[[1L]], states, c(context, "argument"))
        return(walk(right, states, context, pipe = details))
      }
    }
    if (!piped && length(exprs) == 2L && is_magrittr_value_pipe(expression, shadows)) {
      marker <- tree$pipe_binding
      rhs <- magrittr_rhs(expression[[3L]], as.name(marker))
      identity <- if (!is.null(rhs)) call_identity(rhs[[1L]])
      if (!is.null(lookup_io_rule(rule_index, identity)) ||
          is_path_function(identity, list(), shadows)) {
        right <- exprs[[2L]]
        details <- list(
          expression = rhs, identity = identity, parent = id,
          display = magrittr_rhs(expression[[3L]], expression[[2L]])
        )
        pipe_calls[[as.character(right)]] <<- details
        inputs <- walk(exprs[[1L]], states, context)
        inputs <- lapply(inputs, function(state) {
          state$env[[marker]] <- state$value
          state
        })
        return(lapply(walk(right, inputs, context, pipe = details), function(state) {
          state$env[[marker]] <- NULL
          state
        }))
      }
    }
    add_diagnostic(
      "pipe_unsupported",
      id,
      "This pipe or custom infix call could not be interpreted."
    )
    if (!is.null(tree$launch) && "PIPE" %in% tokens && length(exprs) == 2L) {
      # The left expression has its own source site. An unknown consumer
      # may change the working directory before forcing it. Keep that
      # boundary, while allowing an independent absolute input.
      scan_isolated(exprs[[1L]], states, context, "pipe_unsupported")
      scan_isolated(exprs[[2L]], states, context, "pipe_unsupported", piped = TRUE)
    } else {
      scan_isolated(exprs, states, context, "pipe_unsupported", piped = TRUE)
    }
    return(lapply(states, invalidate_state, reason = "pipe_unsupported"))
  }

  walk_for <- function(id, node, expression, states, context, piped) {
    exprs <- node$exprs
    seq_id <- children_expr(node$forcond)[[1L]]
    variable <- as.character(expression[[2L]])
    body <- utils::tail(exprs, 1L)
    inputs <- walk(seq_id, states, context, piped)
    inputs <- block_declarations(inputs, variable, id)
    result <- list()
    controls <- node$controls
    for (state in inputs) {
      sequence <- state$value
      remaining <- limit - iterations
      if (
        sequence$kind != "constant" ||
          controls ||
          length(sequence$value) > remaining
      ) {
        reason <- if (controls) {
          "loop_control_unresolved"
        } else if (sequence$kind == "constant") {
          "expansion_limit"
        } else {
          sequence$reason %or% "non_atomic_sequence"
        }
        add_diagnostic(
          reason,
          id,
          "Loop was inspected without unrolling all iterations."
        )
        summary <- invalidate_state(state, reason)
        summary$env[[variable]] <- unknown_value(reason)
        summary$uncertainty <- unique(c(summary$uncertainty, reason))
        unresolved <- walk_many(
          body,
          list(summary),
          c(context, "loop"),
          piped
        )
        # Zero iterations and later iterations can have different final values.
        result <- c(
          result,
          lapply(unresolved, invalidate_state, reason = reason)
        )
        next
      }
      current <- list(state)
      if (!length(sequence$value)) {
        dormant <- state
        dormant$env[[variable]] <- unknown_value("empty_loop")
        dormant$reachability <- "inactive"
        scan_isolated(body, list(dormant), c(context, "loop"), piped = piped)
        current[[1L]]$env[[variable]] <- known_value(NULL)
      }
      for (i in seq_along(sequence$value)) {
        if (iterations + length(current) > limit) {
          add_diagnostic(
            "expansion_limit",
            id,
            "Loop state expansion budget reached."
          )
          summary <- invalidate_state(current[[1L]], "expansion_limit")
          summary$env[[variable]] <- unknown_value("expansion_limit")
          summary$uncertainty <- unique(c(
            summary$uncertainty,
            "expansion_limit"
          ))
          current <- walk_many(body, list(summary), c(context, "loop"), piped)
          current <- lapply(
            current,
            invalidate_state,
            reason = "expansion_limit"
          )
          break
        }
        iterations <<- iterations + length(current)
        for (j in seq_along(current)) {
          current[[j]]$env[[variable]] <- known_value(sequence$value[[i]])
          current[[j]]$when <- c(
            current[[j]]$when,
            list(paste0(
              tree$script,
              ":",
              tree$location(id)$line,
              ": iteration ",
              i,
              ": ",
              variable,
              " = ",
              paste(deparse(sequence$value[[i]]), collapse = "")
            ))
          )
        }
        current <- walk_many(body, current, c(context, "loop"), piped)
        current <- state_limit(current, id)
      }
      result <- c(result, current)
    }
    result <- state_limit(result, id)
    return(lapply(result, function(state) {
      state$value <- known_value(NULL)
      state
    }))
  }

  walk_call <- function(id, node, expression, states, context, piped, pipe, call) {
    exprs <- node$exprs
    rule <- if (is.null(pipe)) node$rule else lookup_io_rule(rule_index, call)
    shadowed <- is.null(call$package) && isTRUE(call$name %in% shadows)
    if (length(tree$launch$bindings) &&
        isTRUE(call$name %in% c("assign", "delayedAssign", "rm", "remove", "list2env")) &&
        (is.null(call$package) || call$package == "base")) {
      targets <- literal_assign(expression)$name %or% names(tree$launch$bindings)
      states <- block_declarations(states, targets, id)
    }
    if (!is.null(rule) && (!shadowed || identical(rule$package, "project"))) {
      arg <- if (piped) {
        list(expr = NULL, reason = "pipe_unsupported")
      } else {
        path_argument(expression, rule)
      }
      if (!is.null(pipe)) {
        arg["display"] <- list(path_argument(pipe$display, rule)$expr)
      }
      if (!piped && rule$operation %in% c("copy", "move")) {
        matched <- match_io_arguments(expression, rule)
        if ("to" %in% matched$names) arg$destination <- matched$args[[match("to", matched$names)]]
        if (!is.null(pipe)) {
          displayed <- match_io_arguments(pipe$display, rule)
          if ("to" %in% displayed$names) {
            arg$destination_display <- displayed$args[[match("to", displayed$names)]]
          }
        }
      }
      arguments <- as.list(expression)[-1L]
      result <- lapply(states, function(state) {
        effects <- any(vapply(
          arguments,
          function(x) argument_effects(x, state),
          logical(1)
        ))
        observed <- if (effects) {
          invalidate_state(state, "argument_effects_unresolved")
        } else {
          state
        }
        selected_arg <- arg
        if (effects && is.null(arg$reason) && is.null(rule$paths)) {
          original <- eval_in(arg$expr, state)
          if (original$kind == "unknown") {
            selected_arg$reason <- original$reason
          }
        }
        emit(id, observed, rule, selected_arg, context, piped)
        if (call$name %in% c("source", "sys.source", "load")) {
          observed <- invalidate_state(state, "environment_effects_unresolved")
        }
        observed$value <- unknown_value("io_result")
        observed
      })
      scan_isolated(exprs[-1L], states, c(context, "argument"), piped = piped)
      return(result)
    }
    if (
      isTRUE(
        call$name %in%
          c("quote", "expression", "substitute", "bquote", "alist")
      ) &&
        !shadowed &&
        (is.null(call$package) || call$package == "base")
    ) {
      scan_isolated(
        exprs[-1L],
        states,
        c(context, "quoted"),
        "unevaluated_code",
        "quoted",
        piped
      )
      return(lapply(states, function(state) {
        state$value <- unknown_value("unevaluated_code")
        state
      }))
    }
    result <- list()
    if (shadowed && !is.null(rule)) {
      add_diagnostic(
        "shadowed_function",
        id,
        "The standard IO rule is not applied to this shadowed name."
      )
    }
    for (state in states) {
      value <- eval_in(expression, state)
      supported <- is_path_function(call, state$env, shadows) ||
        (isTRUE(state$launch) && value$kind == "constant") ||
        (!is.null(call$name) &&
          !is.null(state$env[[call$name]]) &&
          state$env[[call$name]]$kind == "function" &&
          value$kind == "constant")
      if (!supported) {
        code <- if (shadowed && !is.null(rule)) {
          "shadowed_function"
        } else {
          "unsupported_call"
        }
        add_diagnostic(
          code,
          id,
          "Call effects are unknown; tracked values are invalidated."
        )
        if (!is.null(value$reason) && value$reason == "expansion_limit") {
          add_diagnostic(
            value$reason,
            id,
            "Path helper expansion limit reached."
          )
        }
        scan_isolated(
          if (is.null(call$name)) exprs else exprs[-1L],
          list(state),
          c(context, "argument"),
          "unknown_call_effects",
          piped = piped
        )
        state <- invalidate_state(state, "unknown_call_effects")
      } else if (
        any(vapply(
          as.list(expression)[-1L],
          function(x) argument_effects(x, state),
          logical(1)
        ))
      ) {
        scan_isolated(
          exprs[-1L],
          list(state),
          c(context, "argument"),
          "argument_effects_unresolved",
          piped = piped
        )
        state <- invalidate_state(state, "argument_effects_unresolved")
        value <- unknown_value("argument_effects_unresolved")
      }
      state$value <- value
      result[[length(result) + 1L]] <- state
    }
    return(result)
  }

  walk <- function(id, states, context = character(), piped = FALSE, pipe = NULL) {
    states <- merge_states(states, id)
    key <- as.character(id)
    node <- nodes[[key]]
    if (is.null(node)) {
      node <- flow_node(tree, id, key, rule_index)
      nodes[[key]] <- node
    }
    kind <- node$kind
    tokens <- node$tokens
    exprs <- node$exprs
    if (kind == "unaligned") {
      reason <- "syntax_alignment_unresolved"
      add_diagnostic(reason, id, "Expression could not be aligned with the parsed AST.")
      scan_isolated(exprs, states, context, reason, piped)
      return(lapply(states, invalidate_state, reason = reason))
    }
    expression <- if (is.null(pipe)) node$expression else pipe$expression
    if (kind == "pipe") {
      return(walk_pipe(id, node, expression, states, context, piped))
    }
    if (kind == "definition") {
      # A definition is inspected, but does not execute in the outer state.
      isolated <- list(
        env = list(),
        cwd = NULL,
        when = list(),
        uncertainty = character(),
        reachability = "deferred",
        value = unknown_value("function_not_called")
      )
      for (name in names(expression[[2L]])) {
        isolated$env[[name]] <- unknown_value("function_parameter")
      }
      if (!id %in% deferred_seen) {
        deferred_seen <<- c(deferred_seen, id)
        scan_isolated(exprs, list(isolated), c(context, "function"))
      }
      return(lapply(states, function(state) {
        state$value <- function_value(expression)
        state
      }))
    }
    if (kind == "assignment") {
      rightward <- "RIGHT_ASSIGN" %in% tokens
      rhs <- exprs[[if (rightward) 1L else length(exprs)]]
      lhs <- expression[[2L]]
      result <- walk(rhs, states, context, piped)
      operator <- as.character(expression[[1L]])
      if (operator %in% c("<<-", "->>") || !is.symbol(lhs)) {
        result <- block_declarations(result, all.names(lhs, functions = FALSE), id)
        add_diagnostic(
          "assignment_unresolved",
          id,
          "Replacement or nonlocal assignment invalidates the tracked state."
        )
        return(lapply(
          result,
          invalidate_state,
          reason = "assignment_unresolved"
        ))
      }
      return(lapply(result, function(state) {
        name <- as.character(lhs)
        declaration <- if (isTRUE(state$launch)) tree$launch$bindings[[name]]
        if (!is.null(declaration) && !identical(state$value$value, declaration$value)) {
          # A stale declaration must not restore a previous output after
          # the script reassigns its name and an unknown call intervenes.
          state$blocked_bindings <- union(state$blocked_bindings, name)
          add_diagnostic("launch_binding_conflict", id,
                         "An assignment does not establish the declared binding.")
        }
        state$env[[name]] <- state$value
        state
      }))
    }
    if (kind == "if") {
      tested <- walk(exprs[[1L]], states, context, piped)
      result <- list()
      for (state in tested) {
        value <- state$value
        known <- value$kind == "constant" &&
          is.logical(value$value) &&
          length(value$value) == 1L &&
          !is.na(value$value)
        for (truth in c(TRUE, FALSE)) {
          branch <- state
          branch$when <- c(
            branch$when,
            list(paste0(
              tree$script,
              ":",
              tree$location(id)$line,
              ": ",
              tree$text(exprs[[1L]]),
              " = ",
              truth
            ))
          )
          selected <- !known || identical(value$value, truth)
          if (!selected) {
            branch$reachability <- "inactive"
          }
          body <- if (truth) {
            exprs[[2L]]
          } else if (length(exprs) == 3L) {
            exprs[[3L]]
          } else {
            integer()
          }
          branch$value <- known_value(NULL)
          branches <- walk_many(
            body,
            list(branch),
            c(context, "conditional"),
            piped
          )
          if (selected) result <- c(result, branches)
        }
      }
      return(state_limit(result, id))
    }
    if (kind == "for") {
      return(walk_for(id, node, expression, states, context, piped))
    }
    if (kind == "loop") {
      add_diagnostic(
        "loop_unresolved",
        id,
        "Only finite for loops are unrolled."
      )
      states <- block_declarations(states, bound_names(expression), id)
      summaries <- lapply(states, function(state) {
        state <- invalidate_state(state, "loop_unresolved")
        state$uncertainty <- unique(c(state$uncertainty, "loop_unresolved"))
        state
      })
      walk_many(exprs, summaries, c(context, "loop"), piped)
      return(lapply(summaries, invalidate_state, reason = "loop_unresolved"))
    }
    if (kind == "block") {
      return(walk_many(exprs, states, context, piped))
    }
    call <- if (is.null(pipe)) node$call else pipe$identity
    if (!is.null(call)) {
      return(walk_call(id, node, expression, states, context, piped, pipe, call))
    }
    # Operators and literals have no function-call token. Evaluate only the
    # supported pure subset; inspect other nested expressions in isolation.
    lapply(states, function(state) {
      value <- eval_in(expression, state)
      if (is.call(expression) && argument_effects(expression, state, value)) {
        add_diagnostic(
          "unsupported_expression",
          id,
          "Expression effects are not interpreted."
        )
        scan_isolated(
          exprs,
          list(state),
          context,
          "unknown_call_effects",
          piped = piped
        )
        state <- invalidate_state(state, "unknown_call_effects")
        value <- unknown_value("unknown_call_effects")
      }
      state$value <- value
      state
    })
  }
  initial <- list(
    env = list(),
    cwd = tree$launch$constants$cwd %or% "",
    launch = !is.null(tree$launch),
    when = if (is.null(tree$launch)) list() else list(paste0("launch: ", tree$script)),
    uncertainty = character(),
    reachability = "potential",
    value = known_value(NULL)
  )
  roots <- tree$data$id[
    tree$data$token %in%
      c("expr", "expr_or_assign_or_help") &
      tree$data$parent == 0L
  ]
  walk_many(roots, list(initial), character())
  order <- as.character(tree$data$id)
  order <- order[order %in% names(records)]
  io <- unname(records[order])
  for (i in seq_along(io)) {
    for (issue in io[[i]]$path$unresolved) {
      id <- as.integer(utils::tail(
        strsplit(io[[i]]$id, ":", fixed = TRUE)[[1L]],
        1L
      ))
      add_diagnostic(
        issue$reason,
        id,
        "Path or execution context is not fully resolved."
      )
    }
  }
  list(io = io, io_nodes = as.integer(order), diagnostics = unname(diagnostics),
       path_expressions = unname(path_expressions[order]), pipe_calls = pipe_calls)
}
