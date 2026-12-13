# The baseline keeps the identity evidence needed to check whether a repeated
# IO occurrence still refers to the same code after the project changes.
baseline_identity <- function(entities) {
  records <- lapply(entities, function(entity) list(
    key = entity$key, group = entity$identity_group, content = entity$content_hash
  ))
  records[order(enc2utf8(vapply(records, `[[`, "", "key")), method = "radix")]
}

#' Record the current findings as an audit baseline
#'
#' @param root Project directory to scan.
#' @param file Optional output path for the baseline JSON.
#' @param cache,cache_limit,jobs Summary cache and worker settings.
#' @param min_block_tokens Structural block length passed to \code{audit_project()}.
#' @param include,exclude,max_expansions Scan scope and expansion limit passed to \code{audit_project()}.
#' @param equivalence_levels Structural comparison levels passed to \code{audit_project()}.
#' @param launch Static launch declarations passed to \code{audit_project()}.
#' @returns A baseline list with comparison inputs, findings and IO identities.
#' @export
baseline_audit <- function(
  root, file = NULL, min_block_tokens = 8L, equivalence_levels = character(),
  include = character(), exclude = character(), max_expansions = 100L,
  cache = NULL, cache_limit = 10000L, jobs = 1L, launch = NULL
) {
  session <- static_session(root, include, exclude, max_expansions, cache, cache_limit, jobs,
                            min_block_tokens, equivalence_levels, launch)
  audit <- assemble_audit(session, static_facts(session), traversal = FALSE)
  result <- baseline_from_audit(audit)
  if (!is.null(file)) write_json_document(result, file)
  result
}

baseline_from_audit <- function(audit) {
  findings <- lapply(audit$findings, function(finding) {
    finding[c("key", "determination")]
  })
  keys <- enc2utf8(vapply(findings, `[[`, "", "key"))
  result <- list(
    schema_version = .astr_audit_schema, type = "audit_baseline",
    inputs = audit_comparison_inputs(audit),
    findings = findings[order(keys, method = "radix")],
    io = baseline_identity(audit$io),
    definitions = baseline_identity(audit$definitions)
  )
  result
}

is_baseline <- function(baseline) {
  valid_records <- function(records, fields) {
    is.list(records) && all(vapply(records, function(record) {
      is.list(record) && all(fields %in% names(record)) &&
        all(vapply(record[fields], function(x) {
          is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
        }, logical(1)))
    }, logical(1)))
  }
  is.list(baseline) &&
    identical(baseline$type, "audit_baseline") &&
    identical(baseline$schema_version, .astr_audit_schema) &&
    valid_records(baseline$findings, c("key", "determination")) &&
    all(vapply(baseline$findings, function(finding) {
      finding$determination %in% c("holds", "undetermined")
    }, logical(1))) &&
    valid_records(baseline$io, c("key", "group", "content")) &&
    valid_records(baseline$definitions %or% list(), c("key", "group", "content"))
}

#' Check a project for findings
#'
#' @param root Project directory to scan.
#' @param baseline Baseline JSON path or list returned by
#'   \code{baseline_audit()}. The default is to check without a baseline.
#' @param fail_on Use \code{"new"} for new or newly established warnings,
#'   \code{"any"} for all warnings, or \code{"none"} for reporting only.
#' @param cache,cache_limit,jobs Summary cache and worker settings passed to
#'   \code{audit_project()}.
#' @param min_block_tokens Structural block length passed to \code{audit_project()}.
#' @param include,exclude,max_expansions Scan scope and expansion limit passed to \code{audit_project()}.
#' @param equivalence_levels Structural comparison levels passed to \code{audit_project()}.
#' @param launch Static launch declarations passed to \code{audit_project()}.
#' @param changed Compare to the explicit index, rejoining affected components.
#' @param full Force a complete check. Use the same comparison point when an index exists.
#' @param index_dir Index directory, as in \code{index_audit()}.
#' @param intent Optional local task declaration JSON path or named list.
#'   Compare effects with the explicit index, independently of warning suppression.
#' @param compact Return a bounded summary of new or blocking warnings.
#' @param limit Maximum number of entries per compact section.
#' @returns A list with status, exit code, reasons and warning counts.
#' @export
check_audit <- function(
  root, baseline = NULL, fail_on = c("new", "any", "none"),
  cache = file.path(root, ".astr", "cache"), cache_limit = 10000L, jobs = 1L,
  min_block_tokens = 8L, equivalence_levels = character(),
  include = character(), exclude = character(), max_expansions = 100L, launch = NULL,
  changed = FALSE, full = FALSE, index_dir = file.path(root, ".astr", "index"),
  intent = NULL, compact = FALSE, limit = 20L
) {
  fail_on <- match.arg(fail_on)
  limit <- agent_limit(limit)
  if (!is.logical(compact) || length(compact) != 1L || is.na(compact)) {
    stop("compact must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.logical(changed) || length(changed) != 1L || is.na(changed) ||
      !is.logical(full) || length(full) != 1L || is.na(full) || (changed && full)) {
    stop("Select either --changed or --full.", call. = FALSE)
  }
  session <- static_session(root, include, exclude, max_expansions, cache, cache_limit, jobs,
                            min_block_tokens, equivalence_levels, launch)
  if (!is.null(intent)) intent <- task_intent(intent)
  if (changed || !is.null(intent) || (full && file.exists(file.path(index_dir, "base.jsonl")))) {
    state <- indexed_state(session, index_dir, full)
    if (is.null(baseline)) baseline <- baseline_from_audit(index_as_audit(session, state$base))
    result <- check_report(index_as_audit(session, state$head, state$meta), baseline, fail_on)
    result$type <- "indexed_check"
    result$schema_version <- .astr_agent_schema
    result$snapshot <- state$snapshot
    result$changes <- state$changes
    result$coverage <- focus_coverage(state$head)
    if (!is.null(intent) && result$status == "completed") {
      result$intent <- evaluate_intent(intent, state, session$root)
      result$intent$blocked <- fail_on != "none" && (result$intent$violations > 0L ||
        (intent$on_undetermined == "block" && result$intent$undetermined > 0L))
      if (result$intent$blocked) result$exit_code <- 1L
    }
    if (compact) return(compact_check(result, state$head$warnings, limit))
    return(result)
  }
  audit <- assemble_audit(session, static_facts(session), traversal = FALSE)
  result <- check_report(audit, baseline, fail_on)
  if (compact) {
    unresolved <- Filter(function(x) x$id %in% audit$graph$unresolved_io_ids, audit$io)
    result$coverage <- list(scope = "static_candidates", target_code_executed = FALSE,
                            categories = category_counts(unresolved),
                            scripts = length(audit$scripts), unparsed_scripts = audit$summary$scripts_unparsed,
                            unresolved_io = length(audit$graph$unresolved_io_ids))
    return(compact_check(result, audit$findings, limit))
  }
  result
}

check_report <- function(audit, baseline, fail_on) {
  result <- list(
    schema_version = .astr_audit_schema, type = "audit_check",
    status = "completed", exit_code = 0L, fail_on = fail_on,
    reasons = list(), warnings = list(), blocking_warning_count = 0L
  )
  has_baseline <- !is.null(baseline)
  if (is.character(baseline)) {
    baseline <- read_saved_audit(baseline)
  }
  result$meta <- audit$meta
  if (has_baseline) {
    result$reasons <- if (is_baseline(baseline)) {
      comparison_problems(audit_comparison_inputs(baseline), audit_comparison_inputs(audit))
    } else {
      list(list(code = "invalid_baseline"))
    }
  }
  if (length(result$reasons)) {
    result$status <- "incompatible"
    result$exit_code <- 2L
    return(result)
  }

  previous <- baseline$findings
  known <- vapply(previous, `[[`, "", "determination")
  names(known) <- vapply(previous, `[[`, "", "key")
  warnings <- Filter(function(x) identical(x$severity, "warning"), audit$findings)
  unmatched <- function(previous, entities) {
    current <- baseline_identity(entities)
    if (identical(previous, current)) return(character())
    # Only groups with a repeated occurrence can yield an unmatched identity.
    left <- vapply(previous, function(x) x$group, "")
    right <- vapply(current, function(x) x$group, "")
    ambiguous <- union(left[duplicated(left)], right[duplicated(right)])
    if (!length(ambiguous)) return(character())
    unmatched_entity_keys(compare_entities(previous[left %in% ambiguous], current[right %in% ambiguous]))
  }
  uncertain <- if (has_baseline && length(warnings)) {
    c(unmatched(baseline$io, audit$io), unmatched(baseline$definitions %or% list(), audit$definitions))
  }
  io_keys <- stats::setNames(vapply(audit$io, `[[`, "", "key"), vapply(audit$io, `[[`, "", "id"))
  warnings <- warnings[order(enc2utf8(vapply(warnings, `[[`, "", "key")), method = "radix")]
  result$warnings <- lapply(warnings, function(warning) {
    keys <- c(
      io_keys[unlist(warning$io_ids, use.names = FALSE)],
      unlist(warning$definition_keys, use.names = FALSE)
    )
    old <- unname(known[warning$key])
    transition <- if (any(keys %in% uncertain)) {
      "unmatched"
    } else if (is.na(old)) {
      "new"
    } else if (identical(old, warning$determination)) {
      "persisting"
    } else {
      "determination_changed"
    }
    blocking <- fail_on == "any" ||
      (fail_on == "new" && warning$determination == "holds" && transition != "persisting")
    list(
      key = warning$key, code = warning$code, determination = warning$determination,
      transition = transition, blocking = blocking
    )
  })
  result$blocking_warning_count <- sum(vapply(result$warnings, `[[`, FALSE, "blocking"))
  result$exit_code <- as.integer(result$blocking_warning_count > 0L)
  result
}

static_cli_settings <- function(root, options, cache = NULL) {
  number <- function(name, default) suppressWarnings(as.numeric(options[[name]] %or% default))
  list(
    root = root,
    include = options[["--include"]] %or% character(),
    exclude = options[["--exclude"]] %or% character(),
    max_expansions = number("--max-expansions", 100L),
    min_block_tokens = number("--min-block-tokens", 8L),
    equivalence_levels = equivalence_cli_levels(options[["--equivalence"]]),
    cache = summary_cache_option(options, cache),
    cache_limit = number("--cache-limit", 10000L),
    jobs = number("--jobs", 1L), launch = options[["--launch"]]
  )
}

audit_guard_cli <- function(command, root, args) {
  options <- parse_audit_cli_options(
    args, valued = c("--output", if (command != "baseline") "--index-dir",
                     if (command == "check") c("--baseline", "--fail-on", "--intent", "--format", "--limit")),
    flags = if (command == "check") c("--changed", "--full")
  )
  output <- options[["--output"]]
  protect_audit_inputs(root, options)
  settings <- static_cli_settings(root, options, if (command != "baseline") file.path(root, ".astr", "cache"))
  if (command == "baseline") {
    if (is.null(output) || !nzchar(output)) stop("baseline requires --output FILE.", call. = FALSE)
    do.call(baseline_audit, c(settings, list(file = output)))
    return(0L)
  }
  settings$index_dir <- options[["--index-dir"]] %or% file.path(root, ".astr", "index")
  if (command == "index") {
    result <- do.call(index_audit, settings)
  } else {
    format <- options[["--format"]] %or% "json"
    if (!format %in% c("json", "compact") || (format != "compact" && !is.null(options[["--limit"]]))) {
      stop("Use --format json or --format compact [--limit N].", call. = FALSE)
    }
    result <- do.call(check_audit, c(settings, list(
      baseline = options[["--baseline"]], fail_on = options[["--fail-on"]] %or% "new",
      intent = options[["--intent"]],
      compact = format == "compact", limit = suppressWarnings(as.numeric(options[["--limit"]] %or% 20L)),
      changed = isTRUE(options[["--changed"]]), full = isTRUE(options[["--full"]])
    )))
  }
  write_audit(result, output %or% "")
  result$exit_code %or% 0L
}
