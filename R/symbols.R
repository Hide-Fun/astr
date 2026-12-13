# Bind only forms whose literal name and destination are available at the site.
literal_assign <- function(call) {
  if (!is.call(call)) return(NULL)
  identity <- call_identity(call[[1L]])
  if (!identical(identity$name, "assign") ||
      (!is.null(identity$package) && identity$package != "base")) return(NULL)
  signature <- c("x", "value", "pos", "envir", "inherits", "immediate")
  matched <- match_io_arguments(call, list(formals = signature))
  if (is.null(matched) || any(!matched$names %in% signature)) return(NULL)
  fields <- stats::setNames(matched$args, matched$names)
  name <- fields[["x"]]
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name) ||
      !"value" %in% names(fields) ||
      any(c("pos", "envir", "immediate") %in% names(fields)) ||
      (!is.null(fields$inherits) && !identical(fields$inherits, FALSE))) {
    return(NULL)
  }
  list(name = name, value = fields$value)
}

compile_script_symbols <- function(tree, definitions, shadows) {
  data <- tree$data
  row_by_id <- tree$row_by_id
  expr <- data$token %in% c("expr", "expr_or_assign_or_help")
  scope_by_id <- stats::setNames(
    vapply(definitions, `[[`, "", "key"),
    as.character(vapply(definitions, `[[`, 1L, "node"))
  )
  function_rows <- which(is_function_token(data$token))
  parameter_names <- lapply(data$parent[function_rows], function(id) {
    value <- tree$ast(id)
    if (is.call(value) && length(value) >= 3L) names(value[[2L]])
  })
  names(parameter_names) <- unname(scope_by_id[as.character(data$parent[function_rows])])
  scope_for_node <- rep.int(NA_character_, length(row_by_id))
  scope_for_node[as.integer(names(scope_by_id))] <- scope_by_id
  guarded_node <- logical(length(row_by_id))
  guard <- data$token %in% c("IF", "FOR", "WHILE", "REPEAT", "PIPE", "SPECIAL")
  guarded_node[data$parent[guard]] <- TRUE
  location <- function(row) list(
    line = data$line1[[row]], column = data$col1[[row]],
    end_line = data$line2[[row]], end_column = data$col2[[row]]
  )
  ancestry <- function(id) {
    scopes <- character()
    guarded <- FALSE
    while (id > 0L) {
      scope <- scope_for_node[[id]]
      if (!is.na(scope)) scopes <- c(scopes, scope)
      if (guarded_node[[id]]) guarded <- TRUE
      id <- data$parent[[row_by_id[[id]]]]
    }
    list(scopes = scopes, guarded = guarded)
  }
  ignored <- integer()
  bindings <- list()
  uncertainty <- list()
  add_uncertain <- function(row, reason) {
    uncertainty[[length(uncertainty) + 1L]] <<- list(reason = reason, location = location(row))
  }
  add_binding <- function(row, id, name, target = NULL) {
    context <- ancestry(data$parent[[row]])
    scope <- if (length(context$scopes)) context$scopes[[1L]]
    bindings[[length(bindings) + 1L]] <<- list(
      script = tree$script, name = name, scope = scope, guarded = context$guarded,
      location = location(row), definition = target, node = id
    )
  }
  assignment_parent <- unique(data$parent[data$token %in% c("LEFT_ASSIGN", "RIGHT_ASSIGN", "EQ_ASSIGN")])
  for (id in assignment_parent) {
    row <- row_by_id[[id]]
    rows <- tree$children(id)
    values <- rows[expr[rows]]
    if (length(values) != 2L) next
    rightward <- any(data$token[rows] == "RIGHT_ASSIGN")
    target <- values[[if (rightward) 2L else 1L]]
    rhs <- values[[if (rightward) 1L else 2L]]
    lhs <- tree$ast(data$id[[target]])
    if (is.symbol(lhs)) ignored <- c(ignored, data$id[[target]])
    if (!tree$has_ast(id) || !is.symbol(lhs) ||
        any(data$text[rows] %in% c("<<-", "->>"))) {
      add_uncertain(row, "assignment_environment_unresolved")
      next
    }
    definition <- unname(scope_by_id[as.character(data$id[[rhs]])])
    add_binding(row, id, as.character(lhs), if (!is.na(definition)) definition)
  }

  references <- list()
  add_reference <- function(row, name, kind, parent) {
    context <- ancestry(parent)
    scope <- if (length(context$scopes)) context$scopes[[1L]]
    if (!is.null(name) && any(vapply(parameter_names[context$scopes], function(params) {
      name %in% params
    }, logical(1)))) {
      return(invisible(NULL))
    }
    references[[length(references) + 1L]] <<- list(
      script = tree$script, name = name, kind = kind, scope = scope,
      location = location(row), guarded = context$guarded
    )
  }
  special <- list(
    do.call = c("what", "args", "quote", "envir"),
    get = c("x", "pos", "envir", "mode", "inherits"),
    match.fun = c("FUN", "descend")
  )
  for (id in names(tree$calls)) {
    call <- tree$calls[[id]]
    name <- call$name
    row <- call$row
    if (is.null(name)) {
      add_reference(row, NULL, "unknown_reference", data$parent[[row]])
      next
    }
    standard <- identical(call$package, "base") || (is.null(call$package) && !name %in% shadows)
    if (standard && name %in% c("eval", "evalq", "parse", "assign", "rm", "remove", "attach")) {
      assignment <- if (name == "assign") literal_assign(tree$ast(as.integer(id)))
      if (is.null(assignment)) {
        add_uncertain(row, if (name == "assign") "assignment_environment_unresolved" else "dynamic_environment")
      } else {
        definition <- Filter(function(def) {
          identical(data$parent[[row_by_id[[def$node]]]], as.integer(id))
        }, definitions)
        key <- if (length(definition) == 1L) definition[[1L]]$key
        add_binding(row, as.integer(id), assignment$name, key)
      }
    }
    if (standard && name %in% names(special)) {
      formals <- special[[name]]
      expr <- tree$ast(as.integer(id))
      selected <- path_argument(expr, list(formals = formals, argument = formals[[1L]]))
      matched <- match_io_arguments(expr, list(formals = formals))
      literal <- selected$expr
      known <- is.null(selected$reason) && is.character(literal) && length(literal) == 1L &&
        !is.na(literal) && !any(matched$names %in% c("pos", "envir"))
      add_reference(row, if (known) literal, if (known) {
        if (name == "do.call") "call" else "value"
      } else "unknown_reference", data$parent[[row]])
    }
  }
  symbols <- which(data$token %in% c("SYMBOL", "SYMBOL_FUNCTION_CALL"))
  for (row in symbols) {
    parent <- data$parent[[row]]
    if (!parent || parent %in% ignored) next
    children <- tree$children(parent)
    if (length(children) != 1L) next
    head <- data$token[[row]] == "SYMBOL_FUNCTION_CALL"
    value <- tree$ast(parent)
    if (tree$has_ast(parent) && is.symbol(value)) {
      add_reference(row, as.character(value), if (head) "call" else "value", parent)
    }
  }
  order_records <- function(records) {
    records[order(
      vapply(records, function(x) x$location$line, 1L),
      vapply(records, function(x) x$location$column, 1L),
      method = "radix"
    )]
  }
  bindings <- order_records(bindings)
  counts <- new.env(parent = emptyenv())
  for (i in seq_along(bindings)) {
    binding <- bindings[[i]]
    group <- key_components("binding", script_key(binding$script), binding$scope, binding$name)
    bindings[[i]]$key <- key_components(group, number_key(counts, group))
  }
  references <- order_records(references)
  counts <- new.env(parent = emptyenv())
  for (i in seq_along(references)) {
    ref <- references[[i]]
    group <- key_components(script_key(ref$script), ref$scope, ref$kind, ref$name)
    references[[i]]$key <- key_components(group, number_key(counts, group))
  }
  list(bindings = bindings, references = references, uncertainty = uncertainty)
}

program_sources <- function(program) {
  sites <- list()
  visit <- function(node, guarded = FALSE) {
    if (node$op == "source") {
      sites[[length(sites) + 1L]] <<- list(node = node, guarded = guarded)
    }
    for (child in node$children) visit(child, guarded || node$op != "block")
    for (child in node$body) visit(child, TRUE)
    if (node$op == "assign") visit(node$value, TRUE)
  }
  for (node in program) visit(node)
  sites
}

source_uses_project_environment <- function(node) {
  operand <- node$operand
  args <- operand$arguments
  tags <- names(args) %or% rep("", length(args))
  names(args) <- tags
  false_or_absent <- function(x) {
    is.null(x) || (identical(x$op, "literal") && identical(x$value, FALSE))
  }
  identical(operand$identity$name, "source") &&
    sum(!nzchar(tags)) <= 1L && false_or_absent(args[["local"]]) && false_or_absent(args[["chdir"]])
}

literal_source_path <- function(node, root) {
  literal <- node$path$value
  if (identical(node$path$op, "literal") && is.character(literal) &&
      length(literal) == 1L && !is.na(literal) && nzchar(literal) &&
      !grepl("^~|^[A-Za-z][A-Za-z0-9+.-]*://", literal)) {
    if (grepl("^/|^[A-Za-z]:[/\\\\]", literal)) literal else file.path(root, literal)
  }
}

symbol_source_sites <- function(program, script, root, scripts) {
  lapply(program_sources(program), function(site) {
    node <- site$node
    path <- literal_source_path(node, root)
    target <- NULL
    if (!is.null(path) && file.exists(path)) {
      physical <- normalizePath(path, winslash = "/", mustWork = FALSE)
      if (is_within(physical, root)) {
        relative <- substring(physical, nchar(root) + 2L)
        if (nzchar(relative) && identical(scripts[[relative]]$status, "parsed")) {
          target <- relative
        }
      }
    }
    reason <- if (site$guarded) "source_order_unresolved" else if (!source_uses_project_environment(node)) {
      "source_environment_unresolved"
    } else if (is.null(target)) "source_target_unresolved"
    list(script = script, target = target, location = node$location, io_id = node$io_id, reason = reason)
  })
}
join_script_symbols <- function(summaries, scripts, root, limit) {
  scripts <- stats::setNames(scripts, vapply(scripts, `[[`, "", "path"))
  paths <- sort_keys(names(summaries))
  sites <- stats::setNames(lapply(paths, function(path) {
    symbol_source_sites(summaries[[path]]$program, path, root, scripts)
  }), paths)
  known_sites <- Filter(function(site) is.null(site$reason), unlist(sites, recursive = FALSE))
  if (length(known_sites)) {
    edges <- do.call(rbind, lapply(known_sites, function(site) c(site$script, site$target)))
    graph <- igraph::graph_from_edgelist(edges, directed = TRUE)
    membership <- igraph::components(graph, mode = "strong")$membership
    sites <- lapply(sites, function(records) lapply(records, function(site) {
      if (is.null(site$reason) && membership[[site$script]] == membership[[site$target]]) {
        site$reason <- "source_cycle"
      }
      site
    }))
  }
  bind_by_script <- lapply(summaries, function(summary) summary$symbols$bindings)
  references <- list()
  events <- list()
  uncertainty <- list()
  scope_bindings <- new.env(parent = emptyenv())
  for (path in paths) {
    summary <- summaries[[path]]
    local <- summary$symbols$references
    first <- length(references)
    references <- c(references, local)
    uncertainty[[path]] <- summary$symbols$uncertainty
    for (binding in bind_by_script[[path]]) {
      if (!is.null(binding$scope)) {
        key <- binding$scope
        current <- get0(key, scope_bindings, inherits = FALSE, ifnotfound = list())
        current[[binding$name]] <- c(current[[binding$name]], list(binding))
        assign(key, current, scope_bindings)
      }
    }
    top <- Filter(function(x) is.null(x$scope), bind_by_script[[path]])
    entries <- c(
      lapply(top, function(x) list(type = "binding", value = x)),
      lapply(sites[[path]], function(x) list(type = "source", value = x)),
      lapply(uncertainty[[path]], function(x) list(type = "uncertainty", value = x)),
      lapply(seq_along(local), function(i) {
        list(type = "reference", value = local[[i]], index = first + i)
      })
    )
    end_site <- function(entry, column) {
      pos <- entry$value$location
      field <- if (entry$type == "reference") column else paste0("end_", column)
      pos[[field]]
    }
    events[[path]] <- entries[order(
      vapply(entries, end_site, 1L, "line"),
      vapply(entries, end_site, 1L, "column"),
      method = "radix"
    )]
  }

  all_definitions <- unlist(lapply(summaries, `[[`, "definitions"), recursive = FALSE)
  parents <- stats::setNames(lapply(all_definitions, `[[`, "scope"), vapply(all_definitions, `[[`, "", "key"))
  targets <- new.env(parent = emptyenv())
  chains <- list()
  for (entry in paths) {
    active <- new.env(parent = emptyenv())
    binding_history <- list()
    deferred <- list()
    reasons <- character()
    visited <- character()
    source_steps <- 0L
    segment <- 1L
    invalidate_visibility <- function(reason) {
      reasons <<- c(reasons, reason)
      segment <<- segment + 1L
      active <<- new.env(parent = emptyenv())
    }
    resolve <- function(event) {
      reference <- event$value
      name <- reference$name
      if (is.null(name)) return(invisible(NULL))
      scope <- reference$scope
      candidates <- character()
      local_found <- FALSE
      while (!is.null(scope)) {
        frame <- get0(scope, scope_bindings, inherits = FALSE, ifnotfound = list())
        local <- frame[[name]]
        if (length(local)) {
          # A local name is resolved only if one unguarded binding is known.
          if (length(local) == 1L && !local[[1L]]$guarded) candidates <- local[[1L]]$definition
          local_found <- TRUE
          break
        }
        scope <- parents[[scope]]
      }
      if (!local_found) {
        binding <- get0(name, active, inherits = FALSE)
        candidates <- if (!is.null(binding) && !binding$guarded) binding$definition
      }
      id <- as.character(event$index)
      previous <- get0(id, targets, inherits = FALSE, ifnotfound = character())
      assign(id, unique(c(previous, candidates)), targets)
      invisible(NULL)
    }
    visit <- function(path, stack = character()) {
      if (path %in% stack) {
        invalidate_visibility("source_cycle")
        return(invisible(NULL))
      }
      if (source_steps >= limit) {
        invalidate_visibility("expansion_limit")
        return(invisible(NULL))
      }
      source_steps <<- source_steps + 1L
      visited <<- c(visited, path)
      for (event in events[[path]]) {
        item <- event$value
        if (event$type == "source") {
          if (!is.null(item$reason)) {
            invalidate_visibility(item$reason)
          } else {
            visit(item$target, c(stack, path))
          }
        } else if (event$type == "uncertainty") {
          invalidate_visibility("dynamic_environment")
        } else if (event$type == "binding") {
          binding_history[[length(binding_history) + 1L]] <<- c(
            item, list(sourced = length(stack) > 0L, segment = segment)
          )
          assign(item$name, item, active)
        } else if (is.null(item$scope)) {
          resolve(event)
        } else {
          deferred[[length(deferred) + 1L]] <<- event
        }
      }
      invisible(NULL)
    }
    visit(entry)
    for (event in deferred) resolve(event)
    chains[[entry]] <- list(
      bindings = binding_history, scripts = as.list(unique(visited)),
      reasons = as.list(sort_keys(reasons))
    )
  }
  for (i in seq_along(references)) {
    references[[i]]$definitions <- as.list(sort_keys(get0(
      as.character(i), targets, inherits = FALSE, ifnotfound = character()
    )))
  }
  list(
    index = list(
      bindings = unlist(bind_by_script[paths], recursive = FALSE, use.names = FALSE) %or% list(),
      references = references,
      source_links = unlist(sites, recursive = FALSE, use.names = FALSE) %or% list(),
      source_chains = lapply(paths, function(path) {
        c(list(entry = path), chains[[path]][c("scripts", "reasons")])
      }),
      uncertainty = unlist(lapply(paths, function(path) {
        lapply(uncertainty[[path]], function(issue) c(list(script = path), issue))
      }), recursive = FALSE) %or% list()
    ),
    chains = chains
  )
}
