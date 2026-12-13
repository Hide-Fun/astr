# Bounded agent output. Omit existing non-blocking warnings, never the
# original exit status. Full evidence is available by repeating in JSON mode.
compact_check <- function(result, warnings, limit) {
  bounds <- agent_bounds(limit)
  keep <- Filter(function(x) x$blocking || x$transition != "persisting", result$warnings)
  keep <- keep[order(!vapply(keep, function(x) x$blocking, logical(1)), method = "radix")]
  details <- stats::setNames(warnings, vapply(warnings, function(x) x$key, ""))
  slim <- lapply(bounds$take(keep), function(x) {
    record <- details[[x$key]]
    list(code = x$code, transition = x$transition, determination = x$determination,
         blocking = x$blocking, key_hash = astr_hash(x$key)[[1L]],
         scripts = as.list(bounds$take(index_strings(record$scripts))))
  })
  changes <- result$changes
  issues <- Filter(function(x) x$determination != "not_holds", result$intent$evaluations)
  issues <- issues[order(vapply(issues, function(x) x$determination != "holds", logical(1)), method = "radix")]
  brief <- lapply(bounds$take(issues), function(x) {
    entry <- x[intersect(names(x), c("code", "determination", "blocking", "resolves_with", "path"))]
    entry$count <- length(x$evidence)
    entry$examples <- lapply(bounds$take(x$evidence), function(row) {
      if (is.character(row)) return(row)
      if (!is.null(row$members)) {
        return(list(kind = row$kind, level = row$level, count = length(row$members),
                    scripts = as.list(bounds$take(sort_keys(vapply(row$members, function(x) x$script, ""))))))
      }
      row[intersect(names(row), c("script", "line", "column", "path", "role", "operation", "count"))]
    })
    entry
  })
  totals <- list(
    scripts = length(changes$scripts), paths = length(changes$paths),
    warnings = length(result$warnings), reported = length(keep),
    blocking = result$blocking_warning_count, violations = result$intent$violations %or% 0L,
    undetermined = result$intent$undetermined %or% 0L, unresolved = length(result$intent$unresolved)
  )
  scripts <- bounds$take(changes$scripts %or% list())
  paths <- bounds$take(changes$paths %or% list())
  pending <- lapply(bounds$take(result$intent$unresolved), brief_unresolved, bounds = bounds)
  list(
    schema_version = .astr_agent_schema, type = "compact_check", status = result$status,
    snapshot = result$snapshot, fail_on = result$fail_on, exit_code = result$exit_code,
    limit = limit, truncated = bounds$truncated(), totals = totals, reasons = result$reasons,
    scripts = scripts, paths = paths, warnings = slim, intent = brief, unresolved = pending,
    intent_hash = result$intent$hash, intent_blocked = isTRUE(result$intent$blocked),
    coverage = result$coverage
  )
}
