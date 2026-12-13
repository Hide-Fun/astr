wrapper_arguments <- function(parameters, operands) {
  signature <- names(parameters) %or% character()
  if ("..." %in% signature || any(vapply(operands, function(x) {
    x$op == "missing" || (x$op == "symbol" && x$name == "...")
  }, logical(1)))) return(NULL)
  tags <- names(operands) %or% rep("", length(operands))
  matched <- match_io_tags(tags, signature)
  if (is.null(matched) || any(!nzchar(matched))) return(NULL)
  frame <- stats::setNames(operands, matched)
  for (name in setdiff(signature, matched)) {
    frame[[name]] <- substitute_path_operand(parameters[[name]], frame, character())
  }
  frame
}

substitute_path_operand <- function(operand, bindings, shadows, keep_symbols = FALSE) {
  if (is.null(operand)) return(NULL)
  if (operand$op == "literal") return(operand)
  if (operand$op == "symbol") {
    value <- bindings[[operand$name]]
    if (is.null(value) && keep_symbols) value <- operand
    return(value)
  }
  if (operand$op != "call" || !is_path_function(operand$identity, list(), shadows)) {
    return(NULL)
  }
  args <- lapply(operand$arguments, substitute_path_operand, bindings, shadows, keep_symbols)
  if (any(vapply(args, is.null, logical(1)))) return(NULL)
  operand$arguments <- args
  operand
}

path_operand_symbols <- function(operand) {
  if (is.null(operand)) return(character())
  if (operand$op == "symbol") return(operand$name)
  unlist(lapply(operand$arguments, path_operand_symbols), use.names = FALSE)
}

derive_io_rules <- function(summaries, definitions, io, symbols, limit) {
  result <- list(rules = list(), sites = list(), diagnostics = list())
  definitions <- Filter(function(x) !is.null(x$name), definitions)
  if (!length(definitions)) return(result)
  definitions <- stats::setNames(definitions, vapply(definitions, `[[`, "", "key"))
  io <- stats::setNames(io, vapply(io, `[[`, "", "id"))
  reference_key <- function(script, location, name) {
    key_components(script, location$line, location$column, name)
  }
  call_references <- Filter(function(x) x$kind == "call" && length(x$definitions) == 1L, symbols$references)
  refs <- stats::setNames(call_references, vapply(call_references, function(x) {
    reference_key(x$script, x$location, x$name)
  }, ""))
  callee_for <- function(node, script) {
    identity <- node$operand$identity
    if (is.null(identity$name) || !is.null(identity$package)) return(NULL)
    refs[[reference_key(script, node$location, identity$name)]]$definitions[[1L]]
  }

  wrappers <- list()
  call_sites <- list()
  visit <- function(program, script, in_wrapper = NULL) {
    for (node in program) {
      if (node$op == "function") {
        key <- node$definition
        if (!is.null(key) && !is.null(definitions[[key]]) && length(node$parameters) &&
            !"..." %in% names(node$parameters)) {
          wrappers[[key]] <<- list(
            parameters = node$parameters, body = utils::tail(node$body, 1L), script = script
          )
        }
        visit(utils::tail(node$body, 1L), script, key)
      } else if (node$op == "call") {
        callee <- callee_for(node, script)
        if (is.null(in_wrapper) && !is.null(callee)) {
          call_sites[[length(call_sites) + 1L]] <<- list(
            node = node, script = script, callee = callee
          )
        }
      } else if (node$op == "assign") {
        visit(list(node$value), script, in_wrapper)
      } else {
        visit(node$children, script, in_wrapper)
      }
    }
  }
  for (script in sort_keys(names(summaries))) visit(summaries[[script]]$program, script)
  if (!length(wrappers)) return(result)

  derived <- list()
  dependents <- list()
  analyze <- function(wrapper, key) {
    found <- list()
    shadows <- summaries[[wrapper$script]]$shadows
    visit_body <- function(program, bindings, reachability) {
      for (node in program) {
        if (node$op == "call") {
          base <- if (!is.null(node$io_id)) io[[node$io_id]]
          callee <- callee_for(node, wrapper$script)
          if (!is.null(callee) && !is.null(wrappers[[callee]])) {
            dependents[[callee]] <<- unique(c(dependents[[callee]], key))
          }
          items <- if (!is.null(base) && !is.null(node$path) && is.null(base$destination)) {
            list(list(rule = base$rule, operation = base$operation, resource = base$resource,
              origin = base$key, path = node$path, trail = character(), reachability = "potential",
              file_or_command = isTRUE(node$file_or_command)))
          } else if (!is.null(callee)) {
            derived[[callee]]
          }
          for (item in items) {
            if (key %in% item$trail) next
            path <- item$path
            if (length(item$trail)) {
              supplied <- wrapper_arguments(wrappers[[callee]]$parameters, node$operand$arguments)
              if (is.null(supplied)) next
              path <- substitute_path_operand(path, supplied, shadows)
            }
            path <- substitute_path_operand(path, bindings, shadows)
            if (is.null(path) || !any(path_operand_symbols(path) %in% names(wrapper$parameters))) next
            item_key <- key_components(key, item$origin, path)
            found[[item_key]] <<- list(
              key = item_key, definition = key, rule = item$rule,
              operation = item$operation, resource = item$resource, origin = item$origin,
              path = path, trail = c(key, item$trail),
              file_or_command = isTRUE(item$file_or_command),
              reachability = if (reachability == "conditional" || item$reachability == "conditional") {
                "conditional"
              } else "potential"
            )
          }
          if (is.null(base) && !is_path_function(node$operand$identity, list(), shadows)) {
            bindings <- list()
          }
        } else if (node$op == "assign") {
          if (node$value$op == "call") bindings <- visit_body(list(node$value), bindings, reachability)
          value <- substitute_path_operand(node$value$operand, bindings, shadows)
          bindings[node$name] <- list(value)
        } else if (node$op == "block") {
          bindings <- visit_body(node$children, bindings, reachability)
        } else if (node$op == "source") {
          bindings <- list()
        } else if (node$op %in% c("branch", "opaque")) {
          visit_body(node$children, bindings, "conditional")
          # A branch or opaque effect can change aliases before later calls.
          bindings <- list()
        }
      }
      bindings
    }
    bindings <- lapply(names(wrapper$parameters), function(name) list(op = "symbol", name = name))
    names(bindings) <- names(wrapper$parameters)
    visit_body(wrapper$body, bindings, "potential")
    found[sort_keys(names(found))]
  }
  pending <- sort_keys(names(wrappers))
  for (iteration in seq_len(limit)) {
    if (!length(pending)) break
    changed <- character()
    for (key in pending) {
      current <- analyze(wrappers[[key]], key)
      if (!identical(current, derived[[key]] %or% list())) {
        derived[[key]] <- current
        changed <- c(changed, key)
      }
    }
    pending <- sort_keys(unlist(dependents[changed], use.names = FALSE))
  }
  if (length(pending)) {
    result$diagnostics <- lapply(pending, function(key) {
      def <- definitions[[key]]
      diagnostic("expansion_limit", def$script, "Derived I/O rule expansion budget reached.", def$location)
    })
  }
  for (site in call_sites) {
    items <- derived[[site$callee]]
    if (!length(items)) next
    script <- site$script
    result$sites[[script]][[as.character(site$node$node)]] <- list(
      items = unname(items), parameters = wrappers[[site$callee]]$parameters
    )
  }
  for (key in sort_keys(names(derived))) {
    for (rule in derived[[key]]) {
      rule$trail <- NULL
      result$rules[[length(result$rules) + 1L]] <- rule
    }
  }
  result
}

derived_io_records <- function(site, node, state, script, shadows, rules, root, limit) {
  supplied <- wrapper_arguments(site$parameters, node$operand$arguments)
  function_binding <- state$env[[node$operand$identity$name]]
  lapply(site$items, function(rule) {
    operand <- if (!is.null(supplied)) {
      substitute_path_operand(rule$path, supplied, shadows, keep_symbols = TRUE)
    }
    args_safe <- all(vapply(node$operand$arguments, pure_path_operand, logical(1),
      env = state$env, shadows = shadows, limit = limit
    ))
    value <- if (is.null(operand)) {
      unknown_value("argument_matching_unresolved")
    } else if (!identical(function_binding$definition, rule$definition) || !args_safe) {
      unknown_value("derived_binding_unresolved")
    } else {
      evaluate_path_operand(operand, state$env, shadows, limit)
    }
    if (isTRUE(rule$file_or_command) && value$kind == "constant" &&
        is.character(value$value) && length(value$value) == 1L && !is.na(value$value) &&
        grepl("[[:space:]]", value$value)) {
      value <- unknown_value("file_or_command_unresolved")
    }
    path <- new_path_result(NULL)
    path <- add_path_value(path, value, list(
      cwd = if (state$cwd_known) root,
      when = list(), reachability = "potential", uncertainty = character()
    ), isTRUE(rules[[rule$rule]]$template), limit)
    location <- node$location
    list(
      id = paste(script, location$line, location$column, node$node, rule$key, sep = ":"),
      script = script, call = node$text %or% node$operand$identity$name,
      rule = rule$rule, operation = rule$operation, resource = rule$resource,
      location = location, context = list(), evidence = "static",
      execution = "not_observed", binding = "derived", path = finish_path_result(path),
      derived_rule = rule$key,
      path_operand = operand,
      normalized = key_components(node$operand),
      identity = key_components("derived_io", script_key(script), rule$key, operand)
    )
  })
}

finalize_derived_io <- function(io) {
  hashes <- astr_hash(lapply(io, `[[`, "normalized"))
  counts <- new.env(parent = emptyenv())
  for (i in seq_along(io)) {
    group <- io[[i]]$identity
    ordinal <- number_key(counts, group)
    io[[i]]$identity <- io[[i]]$normalized <- io[[i]]$path_operand <- NULL
    io[[i]]$identity_group <- group
    io[[i]]$key <- key_components(group, ordinal)
    io[[i]]$content_hash <- hashes[[i]]
  }
  io
}
