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
#' @returns A baseline list with comparison inputs, findings and IO identities.
#' @export
baseline_audit <- function(
  root, file = NULL, min_block_tokens = 8L, equivalence_levels = character(),
  include = character(), exclude = character(), max_expansions = 100L,
  cache = NULL, cache_limit = 10000L, jobs = 1L
) {
  audit <- audit_project(root, include = include, exclude = exclude, max_expansions = max_expansions,
                         cache = cache, cache_limit = cache_limit, jobs = jobs,
                         min_block_tokens = min_block_tokens, equivalence_levels = equivalence_levels)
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
  if (!is.null(file)) {
    write_json_document(result, file)
  }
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
#' @returns A list with status, exit code, reasons and warning counts.
#' @export
check_audit <- function(
  root, baseline = NULL, fail_on = c("new", "any", "none"),
  cache = file.path(root, ".astr", "cache"), cache_limit = 10000L, jobs = 1L,
  min_block_tokens = 8L, equivalence_levels = character(),
  include = character(), exclude = character(), max_expansions = 100L
) {
  fail_on <- match.arg(fail_on)
  result <- list(
    schema_version = .astr_audit_schema, type = "audit_check",
    status = "completed", exit_code = 0L, fail_on = fail_on,
    reasons = list(), warnings = list(), blocking_warning_count = 0L
  )
  has_baseline <- !is.null(baseline)
  if (is.character(baseline)) {
    baseline <- read_saved_audit(baseline)
  }
  audit <- audit_project(root, include = include, exclude = exclude, max_expansions = max_expansions, cache = cache, cache_limit = cache_limit, jobs = jobs,
                         min_block_tokens = min_block_tokens, equivalence_levels = equivalence_levels)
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
    if (!identical(previous, current)) unmatched_entity_keys(compare_entities(previous, current))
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

audit_guard_cli <- function(command, root, args) {
  allowed <- if (command == "baseline") "--output" else {
    c("--output", "--baseline", "--fail-on")
  }
  repeatable <- c("--include", "--exclude")
  allowed <- c(allowed, repeatable, "--cache", "--cache-limit", "--jobs", "--max-expansions", "--min-block-tokens", "--equivalence")
  options <- list()
  i <- 1L
  while (i <= length(args)) {
    if (identical(args[[i]], "--no-cache")) {
      if (isTRUE(options[["--no-cache"]])) stop("Repeated --no-cache.", call. = FALSE)
      options[["--no-cache"]] <- TRUE
      i <- i + 1L
      next
    }
    if (i == length(args)) stop("Expected a value for ", args[[i]], ".", call. = FALSE)
    name <- args[[i]]
    if (!name %in% allowed || (name %in% names(options) && !name %in% repeatable) || startsWith(args[[i + 1L]], "--")) {
      stop(sprintf("Invalid or repeated option: %s.", name), call. = FALSE)
    }
    options[[name]] <- c(options[[name]], args[[i + 1L]])
    i <- i + 2L
  }
  output <- options[["--output"]]
  minimum <- suppressWarnings(as.numeric(options[["--min-block-tokens"]] %or% 8L))
  levels <- equivalence_cli_levels(options[["--equivalence"]])
  include <- options[["--include"]] %or% character()
  exclude <- options[["--exclude"]] %or% character()
  expansions <- suppressWarnings(as.numeric(options[["--max-expansions"]] %or% 100L))
  cache <- summary_cache_option(options, if (command == "check") file.path(root, ".astr", "cache"))
  cache_limit <- suppressWarnings(as.numeric(options[["--cache-limit"]] %or% 10000L))
  jobs <- suppressWarnings(as.numeric(options[["--jobs"]] %or% 1L))
  if (command == "baseline") {
    if (is.null(output) || !nzchar(output)) {
      stop("baseline requires --output FILE.", call. = FALSE)
    }
    baseline_audit(root, output, min_block_tokens = minimum, equivalence_levels = levels,
                   include = include, exclude = exclude, max_expansions = expansions,
                   cache = cache, cache_limit = cache_limit, jobs = jobs)
    return(0L)
  }
  result <- check_audit(
    root, options[["--baseline"]], options[["--fail-on"]] %or% "new",
    cache = cache,
    cache_limit = cache_limit, jobs = jobs,
    min_block_tokens = minimum, equivalence_levels = levels,
    include = include, exclude = exclude, max_expansions = expansions
  )
  write_json_document(result, output %or% "")
  result$exit_code
}
