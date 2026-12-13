# Evidence pins the reviewed source, not the truth of a proposed template.
check_evidence <- function(data, root, rules) {
  items <- data$evidence
  keys <- c(names(data$settings), names(data$path_helpers), names(data$wrappers))
  if (!length(items) || anyDuplicated(keys) || !setequal(names(items), keys)) {
    stop("Provide evidence for every declaration.", call. = FALSE)
  }
  for (key in keys) {
    e <- items[[key]]
    fn <- !key %in% names(data$settings)
    required <- c("script", "md5", "line", "reason", if (fn) "definition_hash")
    declaration_fields(e, required, required, "evidence")
    if (!all(vapply(e[setdiff(required, "line")], function(x)
        is.character(x) && length(x) == 1L && !is.na(x) && nzchar(trimws(x)), logical(1))) ||
        !valid_policy_path(e$script, FALSE) || (!fn && e$script != key) ||
        !is.numeric(e$line) || length(e$line) != 1L || !is.finite(e$line) ||
        e$line < 1 || e$line != floor(e$line)) stop("Invalid evidence.", call. = FALSE)
    input <- read_script_input(e$script, root)
    if (!identical(input$script$md5, e$md5)) stop("Stale evidence: ", key, call. = FALSE)
    text <- rawToChar(input$bytes)
    if (e$line > length(strsplit(text, "\n", fixed = TRUE)[[1L]])) stop("Invalid evidence line.")
    if (!fn) next
    summary <- summarize_script(input, index_io_rules(rules), 100L)
    defs <- Filter(function(d) is.null(d$scope) && d$name == key, summary$definitions)
    if (length(defs) != 1L || defs[[1L]]$location$line != e$line ||
        defs[[1L]]$content_hash != e$definition_hash) stop("Stale definition: ", key)
    ast <- infer_ast(summary)
    candidates <- Filter(function(x) is_call_named(x, "<-") && identical(x[[2L]], as.name(key)) &&
      is_call_named(x[[3L]], "function"), as.list(ast))
    rule <- data$wrappers[[key]] %or% data$path_helpers[[key]]
    if (length(candidates) != 1L ||
        !identical(names(candidates[[1L]][[3L]][[2L]]) %or% character(),
                   declaration_strings(rule$formals, "formals"))) stop("Mismatched formals: ", key)
    operations <- unique(unlist(lapply(summary$io, function(x) {
      if (x$location$line >= e$line && x$location$end_line <= defs[[1L]]$location$end_line) x$operation
    })))
    if (!setequal(operations, rule$operation)) stop("Mismatched operations: ", key)
  }
  invisible(TRUE)
}

inference_cli <- function(command, root, args) {
  options <- parse_audit_cli_options(args, c("--output", if (command == "unresolved") "--target"))
  protect_audit_inputs(root, options)
  settings <- static_cli_settings(root, options)
  session <- do.call(static_session, settings)
  out <- list(type = command, status = "completed", target_code_executed = FALSE,
              launch_hash = session$spec$hash, evidence = session$spec$evidence)
  if (command == "validate-declarations") {
    if (!length(session$spec$evidence)) stop("Validation requires --launch with evidence.")
    if (!all(names(session$spec$profiles) %in% session$inventory$scripts)) {
      stop("Declaration outside the discovered scripts.")
    }
    out$status <- "consistent_assumptions"
  } else {
    facts <- static_facts(session)
    if (command == "infer") {
      out <- c(out, facts$inference, list(sources = facts$symbols$source_links,
                 scripts = facts$scripts, definitions = facts$definitions))
    } else {
      target <- options[["--target"]]
      if (!is.null(target) && !target %in% vapply(facts$scripts, function(x) x$path, "")) {
        stop("Unknown target script.")
      }
      out$failures <- facts$inference$failures
      out$items <- list()
      for (x in facts$io) {
        if (!is.null(target) && target != x$script) next
        gaps <- c(x$path$unresolved, x$destination$unresolved)
        if (!length(gaps)) next
        calls <- Filter(function(y) identical(y$origin, x$id), facts$inference$specializations)
        out$items[[length(out$items) + 1L]] <- c(
          x[c("script", "location", "key", "operation", "rule", "call", "classification")],
          list(expression = x$path$expression, alternatives = gaps, specialized = calls,
               needs = if ("function" %in% unlist(x$context)) "caller_arguments_or_runtime_state"
                       else "launch_or_path_value"))
      }
      out$categories <- category_counts(out$items)
    }
  }
  write_json_document(out, options[["--output"]] %or% "")
  0L
}
