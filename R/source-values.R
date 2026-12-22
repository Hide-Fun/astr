# A script's cached program is sufficient for checking whether a value transfer
# could change working directory or hidden bindings. This does not invoke R code
# from the analyzed project.
pure_path_operand <- function(operand, env, shadows, limit = 100L) {
  if (is.null(operand) || operand$op == "unsupported") return(FALSE)
  if (operand$op == "magrittr") {
    return(!"%>%" %in% c(names(env), shadows) &&
             pure_path_operand(operand$lowered, env, shadows, limit))
  }
  if (isTRUE(operand$magrittr) && "%>%" %in% c(names(env), shadows)) return(FALSE)
  if (operand$op != "call") return(TRUE)
  identity <- operand$identity
  control <- is.null(identity$package) && identity$name %in% c("(", "if")
  if (!all(vapply(operand$arguments, pure_path_operand, logical(1),
                  env = env, shadows = shadows, limit = limit))) return(FALSE)
  if (control || is_path_function(identity, env, shadows)) return(TRUE)
  binding <- if (is.null(identity$package)) env[[identity$name]]
  identical(binding$kind, "function_definition") &&
    identical(evaluate_path_operand(operand, env, shadows, limit)$kind, "constant")
}

join_source_values <- function(summaries, source_links, io, diagnostics, rules, root, limit, derived_sites, explicit_rules) {
  links <- Filter(function(link) is.null(link$reason), source_links)
  entries <- sort_keys(c(vapply(links, `[[`, "", "script"), names(derived_sites)))
  if (!length(entries)) return(list(io = io, diagnostics = diagnostics))
  derived_io <- conflict_findings <- conflict_evaluations <- list()
  link_by_io <- stats::setNames(links, vapply(links, `[[`, "", "io_id"))
  operation_ids <- vapply(io, `[[`, "", "id")
  operations <- stats::setNames(io, operation_ids)
  revisions <- new.env(parent = emptyenv())
  refresh <- function(node, state, shadows) {
    if (!state$propagated || is.null(node$io_id) || is.null(node$path)) return(invisible(NULL))
    record <- operations[[node$io_id]]
    if (is.null(record) || length(record$context) || !length(record$path$unresolved)) {
      return(invisible(NULL))
    }
    reasons <- vapply(record$path$unresolved, `[[`, "", "reason")
    if (!all(reasons %in% c(
      "environment_effects_unresolved", "working_directory_unresolved", "unbound_symbol",
      "unsupported_path_expression"
    ))) return(invisible(NULL))
    value <- evaluate_path_operand(node$path, state$env, shadows, limit)
    if (value$kind != "constant" || !is.character(value$value) ||
        length(value$value) != 1L || is.na(value$value)) return(invisible(NULL))
    if (isTRUE(node$file_or_command) && grepl("[[:space:]]", value$value)) {
      return(invisible(NULL))
    }
    rule <- rules[[record$rule]]
    path <- record$path
    path["reason"] <- list(NULL)
    path$resolution <- "unresolved"
    path$candidates <- path$unresolved <- list()
    path <- add_path_value(path, value, list(
      cwd = if (state$cwd_known) summaries[[entry]]$working_directory %or% root,
      when = list(), reachability = "potential", uncertainty = character()
    ), isTRUE(rule$template), limit)
    if (!length(path$unresolved)) {
      record$path <- finish_path_result(path)
      assign(node$io_id, list(record = record, removed_reasons = reasons), revisions)
    }
    invisible(NULL)
  }
  invalid <- function(state) {
    state$env <- list()
    state$value <- unknown_value("environment_effects_unresolved")
    state$cwd_known <- state$complete <- state$propagated <- FALSE
    state
  }
  for (entry in entries) {
    expansion <- 0L
    execute <- function(program, state, shadows, collect, stack) {
      for (node in program) {
        if (isTRUE(node$operand$magrittr) && "%>%" %in% c(names(state$env), shadows)) {
          state <- invalid(state)
          next
        }
        identity <- node$operand$identity
        rebound <- !is.null(identity$name) && is.null(identity$package) &&
          !is.null(state$env[[identity$name]])
        derived <- if (collect && node$op == "call") derived_sites[[entry]][[as.character(node$node)]]
        if (!is.null(derived)) {
          records <- derived_io_records(derived, node, state, entry, shadows, rules,
                                        summaries[[entry]]$working_directory %or% root, limit)
          explicit <- if (!is.null(node$io_id)) operations[[node$io_id]]
          if (!is.null(explicit) && explicit$rule %in% explicit_rules) {
            merged <- reconcile_io_rules(explicit, records, node$path)
            assign(node$io_id, list(
              record = merged$record, removed_reasons = merged$removed_reasons %or% character()
            ), revisions)
            records <- merged$remaining
            if (!is.null(merged$finding)) {
              finding <- merged$finding
              finding$id <- paste0("rule-finding:", length(conflict_findings) + 1L)
              conflict_findings[[length(conflict_findings) + 1L]] <<- finding
              conflict_evaluations[[length(conflict_evaluations) + 1L]] <<- merged$evaluation
            }
          }
          derived_io <<- c(derived_io, records)
          state <- invalid(state)
        } else if (node$op == "source") {
          link <- if (!is.null(node$io_id)) link_by_io[[node$io_id]]
          literal <- node$path$value
          absolute <- is.character(literal) && length(literal) == 1L &&
            grepl("^/|^[A-Za-z]:[/\\\\]", literal)
          arguments_safe <- all(vapply(node$operand$arguments, pure_path_operand,
            logical(1), env = state$env, shadows = shadows, limit = limit
          ))
          if (is.null(link) || rebound || !arguments_safe || (!state$cwd_known && !absolute) ||
              link$target %in% stack || expansion >= limit) {
            state <- invalid(state)
            next
          }
          expansion <<- expansion + 1L
          target <- summaries[[link$target]]
          imported <- state
          imported$complete <- TRUE
          imported <- execute(
            target$program, imported, target$shadows, FALSE, c(stack, link$target)
          )
          if (!imported$complete) {
            state <- invalid(state)
            next
          }
          if (collect) refresh(node, state, shadows)
          imported$complete <- state$complete && imported$complete
          state <- imported
          state$propagated <- TRUE
          state$value <- unknown_value("source_result")
        } else if (node$op == "assign") {
          state <- execute(list(node$value), state, shadows, collect, stack)
          state$env[[node$name]] <- state$value
          if (!state$value$kind %in% c("constant", "function_definition")) {
            state$complete <- FALSE
          }
        } else if (node$op == "block") {
          state <- execute(node$children, state, shadows, collect, stack)
        } else if (node$op == "branch") {
          condition <- node$children[[1L]]$operand
          if (!pure_path_operand(condition, state$env, shadows, limit)) {
            state <- invalid(state)
            next
          }
          value <- evaluate_path_operand(condition, state$env, shadows, limit)
          if (value$kind != "constant" || !is.logical(value$value) ||
              length(value$value) != 1L || is.na(value$value)) {
            state <- invalid(state)
          } else if (value$value) {
            state <- execute(list(node$children[[2L]]), state, shadows, collect, stack)
          } else if (length(node$children) == 3L) {
            state <- execute(list(node$children[[3L]]), state, shadows, collect, stack)
          } else {
            state$value <- known_value(NULL)
          }
        } else if (node$op == "function") {
          state$value <- list(kind = "function_definition", definition = node$definition,
                              syntax = node$syntax, shadows = shadows)
        } else if (node$op == "call" && !is.null(node$io_id)) {
          arguments <- node$operand$arguments
          if (rebound || identical(identity$name, "load") ||
              !all(vapply(arguments, pure_path_operand, logical(1), env = state$env, shadows = shadows, limit = limit))) {
            state <- invalid(state)
            next
          }
          if (collect) refresh(node, state, shadows)
          state$value <- unknown_value("io_result")
        } else if (pure_path_operand(node$operand, state$env, shadows, limit)) {
          state$value <- evaluate_path_operand(node$operand, state$env, shadows, limit)
          if (state$value$kind != "constant") state$complete <- FALSE
        } else {
          state <- invalid(state)
        }
      }
      state
    }
    execute(summaries[[entry]]$program, list(
      env = list(), value = known_value(NULL),
      complete = TRUE, cwd_known = TRUE, propagated = FALSE
    ), summaries[[entry]]$shadows, TRUE, entry)
  }

  appended <- finalize_derived_io(derived_io)
  if (!length(revisions)) return(list(io = c(io, appended), diagnostics = diagnostics))
  removed <- new.env(parent = emptyenv())
  diag_key <- function(script, location, expression) key_components(script, location, expression)
  for (i in seq_along(io)) {
    revision <- get0(io[[i]]$id, revisions, inherits = FALSE)
    if (is.null(revision)) next
    item <- io[[i]]
    key <- diag_key(item$script, item$location, item$call)
    if (nchar(key, type = "bytes") <= 10000L) assign(key, revision$removed_reasons, removed)
    io[[i]] <- revision$record
  }
  diagnostics <- Filter(function(item) {
    key <- diag_key(item$script, item$location, item$expression)
    nchar(key, type = "bytes") > 10000L ||
      !item$code %in% get0(key, removed, inherits = FALSE)
  }, diagnostics)
  list(
    io = c(io, appended), diagnostics = diagnostics, findings = conflict_findings,
    evaluations = conflict_evaluations
  )
}
