# Bounded agent output. Omit existing non-blocking warnings, never the
# original exit status. Full evidence is available by repeating in JSON mode.
compact_check <- function(result, warnings, limit) {
  keep <- Filter(function(x) x$blocking || x$transition != "persisting", result$warnings)
  details <- stats::setNames(warnings, vapply(warnings, function(x) x$key, ""))
  slim <- lapply(utils::head(keep, limit), function(x) {
    record <- details[[x$key]]
    list(code = x$code, transition = x$transition, determination = x$determination,
         blocking = x$blocking, key_hash = astr_hash(x$key)[[1L]],
         scripts = as.list(utils::head(index_strings(record$scripts), limit)))
  })
  changes <- result$changes
  issues <- Filter(function(x) x$determination != "not_holds", result$intent$evaluations)
  brief <- lapply(utils::head(issues, limit), function(x) {
    entry <- x[intersect(names(x), c("code", "determination", "blocking", "resolves_with", "path"))]
    entry$count <- length(x$evidence)
    entry$examples <- lapply(utils::head(x$evidence, limit), function(row) {
      if (is.character(row)) return(row)
      if (!is.null(row$members)) {
        return(list(kind = row$kind, level = row$level, count = length(row$members),
                    scripts = as.list(utils::head(sort_keys(vapply(row$members, function(x) x$script, "")), limit))))
      }
      row[intersect(names(row), c("script", "line", "column", "path", "role", "operation", "count"))]
    })
    entry
  })
  totals <- list(
    scripts = length(changes$scripts), paths = length(changes$paths),
    warnings = length(result$warnings), reported = length(keep),
    blocking = result$blocking_warning_count, violations = result$intent$violations %or% 0L,
    undetermined = result$intent$undetermined %or% 0L
  )
  truncated <- any(c(totals$scripts, totals$paths, totals$reported, length(issues)) > limit) ||
    any(vapply(issues, function(x) length(x$evidence) > limit, logical(1)))
  list(
    schema_version = .astr_agent_schema, type = "compact_check", status = result$status,
    snapshot = result$snapshot, fail_on = result$fail_on, exit_code = result$exit_code,
    limit = limit, truncated = truncated, totals = totals, reasons = result$reasons,
    scripts = utils::head(changes$scripts %or% list(), limit),
    paths = utils::head(changes$paths %or% list(), limit),
    warnings = slim, intent = brief,
    intent_hash = result$intent$hash, intent_blocked = isTRUE(result$intent$blocked),
    coverage = result$coverage
  )
}
