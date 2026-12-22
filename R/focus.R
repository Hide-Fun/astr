agent_limit <- function(limit) {
  if (!is.numeric(limit) || length(limit) != 1L || !is.finite(limit) ||
      limit < 1 || limit > .Machine$integer.max || limit != floor(limit)) {
    stop("limit must be a positive integer.", call. = FALSE)
  }
  as.integer(limit)
}

# Track nested lists as well as top-level sections. Truncation is a
# presentation operation and must never change a verdict or a total.
agent_bounds <- function(limit) {
  truncated <- FALSE
  take <- function(x) {
    if (length(x) <= limit) return(x)
    truncated <<- TRUE
    utils::head(x, limit)
  }
  list(limit = limit, take = take, truncated = function() truncated)
}

bounded_sections <- function(sections, bounds) {
  totals <- lengths(sections)
  rows <- lapply(sections, function(x) unname(bounds$take(x)))
  c(list(limit = bounds$limit, truncated = bounds$truncated(), totals = as.list(totals)), rows)
}

focus_targets <- function(target, session, snapshot) {
  root <- session$root
  prefix <- regmatches(target, regexec("^(script|function|path):(.+)$", target))[[1L]]
  query <- if (length(prefix)) prefix[[3L]] else target
  requested <- if (length(prefix)) prefix[[2L]]
  query <- sub("^(\\./)+", "", query)
  relative <- index_relative(query, root)
  result <- list()
  add <- function(type, key, label, script = NULL) {
    result[[length(result) + 1L]] <<- list(type = type, key = key, label = label, script = script)
  }
  if (is.null(requested) || requested == "script") {
    script <- snapshot$parts[[relative]]$script
    if (is.null(script)) {
      keys <- vapply(snapshot$parts, function(x) x$script$key, "")
      if (relative %in% keys) script <- snapshot$parts[[match(relative, keys)]]$script
    }
    if (!is.null(script)) add("script", script$key, script$path, script$path)
  }
  if (is.null(requested) || requested == "function") {
    for (part in snapshot$parts) {
      for (def in part$definitions) {
        if (identical(def$key, query) || identical(def$name, query)) {
          add("function", def$key, def$name, def$script)
        }
      }
    }
  }
  if (is.null(requested) || requested == "path") {
    path <- if (grepl("^/|^[A-Za-z]:[/\\\\]", query)) query else file.path(root, query)
    inventory <- vapply(session$inventory$files, function(x) x$path, "")
    recorded <- snapshot$probes[[path]]$key
    if (!is.null(recorded) || !is.null(snapshot$reverse[[paste0("path:", path)]]) ||
        relative %in% inventory || identical(requested, "path")) {
      identity <- if (is.null(recorded)) inspect_graph_path(path, root)
      key <- recorded %or% file_key(identity$match_path, identity$identity == "unresolved")
      add("path", key, index_relative(key, root))
    }
  }
  keys <- vapply(result, function(x) key_components(x$type, x$key), "")
  result[order(enc2utf8(keys), method = "radix")]
}

focus_lookup <- function(snapshot, kind, values) {
  sort_keys(index_neighbours(snapshot$reverse, index_terms(kind, values)))
}

# Only walk adjacent scripts; the full graph's long per-edge keys are
# unnecessary when the consumer requests a set of related scripts.
focus_walk <- function(snapshot, seed, direction, omit = character()) {
  seen <- omit
  frontier <- setdiff(seed, seen)
  while (length(frontier)) {
    seen <- c(seen, frontier)
    edges <- lapply(snapshot$parts[frontier], function(x) x$edges)
    values <- function(field) index_strings(lapply(edges, function(e) e[[field]]))
    next_nodes <- if (direction == "upstream") {
      c(values("sources"), focus_lookup(snapshot, "writes", values("reads")),
        focus_lookup(snapshot, "defines", values("calls")))
    } else {
      c(focus_lookup(snapshot, "sources", frontier), focus_lookup(snapshot, "reads", values("writes")),
        focus_lookup(snapshot, "calls", values("defines")))
    }
    frontier <- setdiff(next_nodes, seen)
  }
  sort_keys(setdiff(seen, omit))
}

focus_related <- function(snapshot, selected, root) {
  key <- selected$key
  script <- selected$script
  if (selected$type == "path") {
    upstream <- focus_walk(snapshot, focus_lookup(snapshot, "writes", key), "upstream")
    downstream <- focus_walk(snapshot, focus_lookup(snapshot, "reads", key), "downstream")
    direct <- focus_lookup(snapshot, "path", key)
  } else if (selected$type == "script") {
    upstream <- setdiff(focus_walk(snapshot, script, "upstream"), script)
    downstream <- setdiff(focus_walk(snapshot, script, "downstream"), script)
    direct <- script
  } else {
    calls <- Filter(function(x) x$kind == "call" && identical(x$scope, key), snapshot$parts[[script]]$calls)
    providers <- index_strings(lapply(calls, function(x) x$definition))
    upstream <- focus_walk(snapshot, focus_lookup(snapshot, "defines", providers), "upstream", script)
    downstream <- focus_walk(snapshot, focus_lookup(snapshot, "calls", key), "downstream")
    direct <- script
  }
  parts <- snapshot$parts[direct]
  if (selected$type == "function") {
    parts[[1L]]$io <- Filter(function(x) identical(x$owner, key), parts[[1L]]$io)
  }
  effects <- index_effects(parts, root)
  if (selected$type == "path") {
    effects <- Filter(function(x) identical(x$path, selected$label), effects)
  }
  outputs <- Filter(function(x) x$role == "write", effects)
  actual <- if (selected$type == "path") key else sort_keys(vapply(effect_paths(outputs), function(path) {
    if (grepl("^/|^[A-Za-z]:[/\\\\]", path)) path else file.path(root, path)
  }, ""))
  writers <- focus_lookup(snapshot, "writes", actual)
  peers <- index_effects(snapshot$parts[writers], root)
  addresses <- vapply(actual, index_relative, "", root = root, USE.NAMES = FALSE)
  peers <- Filter(function(x) x$operation == "write" && x$path %in% addresses, peers)
  # The requested script's own writes already appear in effects. Only
  # repeat them to show all sites competing for the same output.
  if (selected$type != "path") {
    paths <- effect_paths(peers)
    peers <- peers[duplicated(paths) | duplicated(paths, fromLast = TRUE)]
  }
  related <- sort_keys(c(direct, upstream, downstream, writers))
  list(upstream = upstream, downstream = downstream, effects = effects,
       writers = peers, related = related, direct = direct, parts = parts)
}

focus_coverage <- function(snapshot) {
  parts <- snapshot$parts
  io <- index_flatten(parts, "io")
  unknown <- Filter(function(x) isTRUE(x$unresolved), io)
  pending <- Filter(function(x) isTRUE(x$potential) && x$operation %in% c("write", "copy", "move"), unknown)
  list(
    scope = "static_candidates", target_code_executed = FALSE, scripts = length(parts),
    unparsed_scripts = sum(vapply(parts, function(x) x$script$status != "parsed", logical(1))),
    categories = category_counts(unknown), unresolved_io = length(unknown), unresolved_writers = length(pending),
    unknown_calls = sum(vapply(parts, function(x) length(x$unknown), 1L))
  )
}

focus_writer <- function(selected, links, coverage) {
  if (selected$type != "path") return(NULL)
  if (length(links$writers)) return(audit_determination("holds"))
  if (coverage$unparsed_scripts || coverage$unresolved_writers || coverage$unknown_calls ||
      startsWith(selected$key, "unresolved:") || any(vapply(links$effects, function(x) {
        x$role == "write"
      }, logical(1)))) {
    return(audit_determination("undetermined", "unresolved_path", "writer_coverage_incomplete", "/io"))
  }
  audit_determination("not_holds")
}

brief_effect <- function(x) x[c("script", "line", "column", "role", "operation", "path")]
brief_unresolved <- function(x, bounds) {
  row <- x[c("script", "line", "column", "operation", "rule")]
  row$classification <- x$classification
  row$reasons <- bounds$take(x$reasons)
  row$symbols <- bounds$take(x$symbols)
  row
}

focus_duplicates <- function(snapshot, selected, bounds) {
  if (selected$type == "path") return(list())
  structures <- snapshot$parts[[selected$script]]$structures
  if (selected$type == "function") {
    structures <- Filter(function(x) x$key == selected$key, structures)
  }
  groups <- vapply(structures, function(x) x$group, "")
  candidates <- focus_lookup(snapshot, "structure", groups)
  classes <- index_duplicates(snapshot$parts[candidates])
  unname(lapply(classes[intersect(names(classes), groups)], function(items) {
    list(kind = items[[1L]]$kind, level = items[[1L]]$level, count = length(items),
         members = lapply(bounds$take(items), function(x) x[c("script", "line", "column")]))
  }))
}

#' Inspect the current neighbourhood of a script, path, or function
#'
#' @param target Script name, output path, function name, or explicit
#'   \code{script:}, \code{path:}, or \code{function:} selector. An explicit
#'   path can name a prospective output that does not exist yet.
#' @inheritParams index_audit
#' @param limit Maximum entries per section. Counts refer to untruncated sections.
#' @details Uses the current project and a matching index. If no comparison
#'   point exists, constructs a temporary projection without saving an index.
#'   A resolved selector is distinct from evidence of a writer.
#' @returns A bounded static context with related scripts and I/O evidence.
#' @export
focus_audit <- function(
  target, root = ".", index_dir = file.path(root, ".astr", "index"), limit = 20L,
  include = character(), exclude = character(), max_expansions = 100L,
  cache = file.path(root, ".astr", "cache"), cache_limit = 10000L, jobs = 1L,
  min_block_tokens = 8L, equivalence_levels = character(), launch = NULL
) {
  if (!is.character(target) || length(target) != 1L || is.na(target) || !nzchar(target)) {
    stop("target must be a nonempty string.", call. = FALSE)
  }
  bounds <- agent_bounds(agent_limit(limit))
  session <- static_session(root, include, exclude, max_expansions, cache, cache_limit, jobs,
                            min_block_tokens, equivalence_levels, launch)
  directory <- index_directory(session$root, index_dir)
  if (file.exists(index_file(directory, "base"))) {
    state <- indexed_state(session, directory)
    current <- state$head
  } else {
    state <- NULL
    session$indexing <- TRUE
    facts <- static_facts(session)
    current <- index_projection(session, facts, index_labels(session, facts))
  }
  matches <- focus_targets(target, session, current)
  header <- list(schema_version = .astr_agent_schema, type = "audit_focus", query = target,
                 snapshot = state$snapshot, coverage = focus_coverage(current))
  if (length(matches) != 1L) {
    return(c(header, list(status = if (length(matches)) "ambiguous" else "not_found"),
             bounded_sections(list(candidates = matches), bounds)))
  }
  selected <- matches[[1L]]
  links <- focus_related(current, selected, session$root)
  warnings <- Filter(function(x) any(index_strings(x$scripts) %in% links$related), current$warnings)
  unknown <- if (selected$type == "path") {
    Filter(function(x) x$potential && x$operation %in% c("write", "copy", "move"), index_pending(current$parts))
  } else index_pending(links$parts)
  sections <- list(
    upstream = as.list(links$upstream), downstream = as.list(links$downstream),
    writers = lapply(links$writers, brief_effect), effects = lapply(links$effects, brief_effect),
    unresolved = lapply(unknown, brief_unresolved, bounds = bounds),
    warnings = lapply(warnings, function(x) list(
      code = x$code, determination = x$determination, scripts = as.list(bounds$take(index_strings(x$scripts))),
      key_hash = astr_hash(x$key)[[1L]]
    )),
    duplicates = focus_duplicates(current, selected, bounds)
  )
  c(header, list(status = "resolved", target = selected,
                 writer = focus_writer(selected, links, header$coverage)),
    bounded_sections(sections, bounds))
}
