intent_options <- c(
  new_output = "allow_new_outputs", new_input = "allow_new_inputs",
  new_writer = "allow_new_writers", removed_output = "allow_removed_outputs",
  broken_dependency = "allow_broken_dependencies", new_delete = "allow_new_deletes",
  new_search = "allow_new_searches", new_duplicate = "allow_new_duplicates",
  new_unresolved = "allow_new_unresolved", new_unknown_call = "allow_new_unknown_calls"
)

task_intent <- function(value) {
  intent <- declaration_input(value, "intent")
  paths <- c("scripts", "expected_outputs", "expected_inputs")
  declaration_fields(intent, c(paths, intent_options, "on_undetermined"), label = "intent")
  if (is.null(intent$on_undetermined)) intent$on_undetermined <- "report"
  if (!is.character(intent$on_undetermined) || length(intent$on_undetermined) != 1L ||
      !intent$on_undetermined %in% c("block", "report")) {
    stop("on_undetermined must be block or report.", call. = FALSE)
  }
  for (name in intersect(paths, names(intent))) {
    values <- declaration_strings(intent[[name]], name, empty = name != "scripts")
    if (!all(vapply(values, valid_policy_path, logical(1), directory = FALSE))) {
      stop("Intent paths must be exact project-relative files.", call. = FALSE)
    }
    intent[[name]] <- sort_keys(values)
  }
  if (!length(intent$scripts) && !length(intent$expected_outputs)) {
    stop("Intent requires scripts or expected outputs.", call. = FALSE)
  }
  for (name in intersect(intent_options, names(intent))) {
    x <- intent[[name]]
    if (!is.logical(x) || length(x) != 1L || is.na(x)) {
      stop(name, " must be a single logical value.", call. = FALSE)
    }
  }
  intent
}

# Match sites by their static identities, never by nearby line numbers.
# Preserve separate roles for copy/move, delete and discovery.
index_effects <- function(parts, root) {
  rows <- list()
  for (part in parts) {
    for (record in part$io) {
      for (target in record$targets) {
        if (target$reachability != "potential") next
        rows[[length(rows) + 1L]] <- list(
          script = record$script, line = record$location$line, column = record$location$column,
          path = index_relative(target$path, root), role = target$role,
          operation = record$operation, key = record$key, rule = record$rule
        )
      }
    }
  }
  unique(rows)
}

index_pending <- function(parts) {
  pending <- list()
  for (part in parts) {
    for (record in part$io) {
      if (!isTRUE(record$unresolved)) next
      pending[[length(pending) + 1L]] <- list(
        script = record$script, line = record$location$line, column = record$location$column,
        operation = record$operation, resource = record$resource, rule = record$rule, key = record$key,
        reasons = as.list(index_strings(record$reasons)), symbols = as.list(index_strings(record$symbols)),
        potential = isTRUE(record$potential)
      )
    }
  }
  pending
}

index_duplicates <- function(parts) {
  members <- list()
  for (part in parts) {
    for (item in part$structures) {
      members[[length(members) + 1L]] <- list(
        group = item$group, key = item$key, script = part$script$path, line = item$location$line,
        column = item$location$column, level = item$level, kind = item$kind
      )
    }
  }
  groups <- split(members, vapply(members, function(x) x$group, ""))
  groups <- groups[lengths(groups) > 1L]
  groups[sort_keys(names(groups))]
}

new_duplicates <- function(before, after) {
  old <- index_duplicates(before)
  new <- index_duplicates(after)
  ids <- function(members) vapply(members, function(item) item$key, "")
  added <- Filter(function(group) length(setdiff(ids(new[[group]]), ids(old[[group]]))) > 0L, names(new))
  unname(lapply(new[added], function(group) {
    list(level = group[[1L]]$level, kind = group[[1L]]$kind, members = group)
  }))
}

index_unknown_calls <- function(parts) {
  result <- list()
  for (part in parts) {
    hits <- index_strings(part$unknown)
    if (!length(hits)) next
    groups <- table(hits)
    result[[part$script$path]] <- as.list(groups)
  }
  result
}

new_unknown_calls <- function(before, after) {
  old <- index_unknown_calls(before)
  new <- index_unknown_calls(after)
  result <- list()
  for (script in sort_keys(names(new))) {
    for (id in sort_keys(names(new[[script]]))) {
      n <- new[[script]][[id]] - (old[[script]][[id]] %or% 0L)
      if (n > 0L) result[[length(result) + 1L]] <- list(script = script, key = id, count = n)
    }
  }
  result
}

effect_paths <- function(rows) vapply(rows, function(x) x$path, "", USE.NAMES = FALSE)

# Return all changes, even those which the task explicitly permits.
# A downstream script may still find a stale output on disk after its
# producer disappears; an existence check alone cannot detect this case.
intent_changes <- function(before, after, root) {
  old <- index_effects(before, root)
  new <- index_effects(after, root)
  sites <- function(rows) vapply(rows, function(x) key_components(x$key, x$role, x$path), "")
  old_keys <- sites(old)
  new_keys <- sites(new)
  added <- new[!new_keys %in% old_keys]
  removed <- old[!old_keys %in% new_keys]
  role <- function(rows, value) Filter(function(x) x$role == value, rows)
  change <- function(kind) {
    access <- function(rows) vapply(rows, function(x) key_components(x$script, x$path), "")
    selected <- role(added, kind)
    selected[!access(selected) %in% access(role(old, kind))]
  }
  writers <- function(rows) Filter(function(x) x$operation == "write", rows)
  previous <- effect_paths(writers(old))
  current <- effect_paths(writers(new))
  lost <- setdiff(previous, current)
  input <- role(new, "read")
  unresolved <- index_pending(after)
  previous_io <- index_pending(before)
  pending_keys <- function(items) vapply(items, function(x) key_components(x$key, x$reasons, x$potential), "")
  list(
    new_output = change("write"), new_input = change("read"),
    new_writer = Filter(function(x) x$role == "write" && x$path %in% previous, added),
    removed_output = Filter(function(x) x$operation == "write" && x$path %in% lost, removed),
    broken_dependency = Filter(function(x) x$operation == "read" && x$path %in% lost, input),
    new_delete = role(added, "delete"), new_search = role(added, "search"),
    new_duplicate = new_duplicates(before, after),
    new_unresolved = unresolved[!pending_keys(unresolved) %in% pending_keys(previous_io)],
    new_unknown_call = new_unknown_calls(before, after)
  )
}

# Losing the last resolved site is a change in evidence. Its replacement
# might still write to the old address. Only count confirmed losses as
# violations, while keeping the complete difference in intent.changes.
uncertain_losses <- function(delta, after, root) {
  if (!length(delta$removed_output)) return(character())
  could_write <- function(x) x$potential && x$operation %in% c("write", "copy", "move")
  if (any(vapply(delta$new_unresolved, could_write, logical(1)))) {
    return(unique(effect_paths(delta$removed_output)))
  }
  unresolved <- Filter(could_write, index_pending(after))
  affected <- c(vapply(unresolved, function(x) x$script, ""),
                names(Filter(function(x) x$script$status != "parsed" || length(x$unknown), after)))
  possible <- Filter(function(x) x$script %in% affected, delta$removed_output)
  transfers <- Filter(function(x) x$role == "write" && x$operation != "write", index_effects(after, root))
  unique(effect_paths(c(possible, transfers)))
}

intent_evaluation <- function(code, hits, uncertain = FALSE, reason = "unresolved_io", pointer = "/io",
                              kind = "unresolved_path") {
  result <- if (length(hits)) {
    audit_determination("holds")
  } else if (uncertain) {
    audit_determination("undetermined", kind, reason, pointer)
  } else audit_determination("not_holds")
  c(list(code = code, evidence = hits), result)
}

intent_paths <- function(paths, root) {
  vapply(paths, function(path) {
    identity <- inspect_graph_path(file.path(root, path), root)
    if (identity$identity == "unresolved") return(NA_character_)
    index_relative(identity$match_path, root)
  }, "", USE.NAMES = FALSE)
}

# An explicit request concerns *candidate* paths in the declared scripts.
# Extra effects elsewhere still count. Unknowns never erase a known breach.
evaluate_intent <- function(intent, state, root) {
  scripts <- names(state$head$parts)
  declared <- intent$scripts %or% character()
  changes <- index_strings(state$changes$scripts)
  outputs <- intent_paths(intent$expected_outputs, root)
  inputs <- intent_paths(intent$expected_inputs, root)
  changed_paths <- index_strings(state$changes$paths)
  watched_paths <- vapply(c(changed_paths, intent$expected_outputs), function(path) {
    if (grepl("^/|^[A-Za-z]:[/\\\\]", path)) path else file.path(root, path)
  }, "", USE.NAMES = FALSE)
  labels <- index_path_labels(watched_paths)
  watched <- c(changes, declared, index_neighbours(state$head$reverse, labels),
               index_neighbours(state$base$reverse, labels))
  affected <- index_closure(state$base, watched, state$head)
  before <- state$base$parts[intersect(names(state$base$parts), affected)]
  after <- state$head$parts[intersect(scripts, affected)]
  selected <- if (length(declared)) intersect(scripts, declared) else scripts
  focus <- state$head$parts[selected]
  pending <- Filter(function(x) x$potential, index_pending(focus))
  unknown <- sum(vapply(focus, function(x) length(x$unknown), 1L))
  invalid <- length(setdiff(declared, scripts)) > 0L ||
    any(vapply(focus, function(x) x$script$status != "parsed", logical(1)))
  uncertain <- function(operations, search = FALSE) {
    invalid || any(vapply(pending, function(x) {
      x$operation %in% operations && (x$resource == "search") == search
    }, logical(1)))
  }
  delta <- intent_changes(before, after, root)
  losses <- uncertain_losses(delta, after, root)
  results <- list()
  add <- function(row) results[[length(results) + 1L]] <<- row
  if (length(declared)) {
    add(intent_evaluation("unexpected_script", as.list(setdiff(changes, declared))))
    if (invalid) {
      add(intent_evaluation("script_unavailable", list(), TRUE, "script_not_parsed", "/scripts",
                            "unsupported_syntax"))
    }
  }
  if (length(outputs)) {
    current <- index_effects(focus, root)
    writers <- Filter(function(x) x$operation == "write", current)
    transfers <- Filter(function(x) x$role == "write" && x$operation != "write", current)
    missing <- which(!outputs %in% effect_paths(writers))
    for (j in seq_along(outputs)) {
      if (!j %in% missing) next
      incomplete <- uncertain(c("write", "copy", "move")) || unknown > 0L ||
        is.na(outputs[[j]]) || outputs[[j]] %in% effect_paths(transfers)
      row <- intent_evaluation("missing_expected_output",
                               if (incomplete) list() else list(intent$expected_outputs[[j]]),
                               incomplete, "expected_writer_unresolved")
      row$path <- intent$expected_outputs[[j]]
      add(row)
    }
    if (!length(missing)) add(intent_evaluation("missing_expected_output", list()))
  }
  for (code in names(intent_options)) {
    if (!identical(intent[[intent_options[[code]]]], FALSE)) next
    hits <- delta[[code]]
    if (code == "new_output") hits <- hits[!effect_paths(hits) %in% outputs]
    if (code == "new_input") hits <- hits[!effect_paths(hits) %in% inputs]
    incomplete <- switch(code,
      new_output = uncertain(c("write", "copy", "move")) || anyNA(outputs),
      new_writer = uncertain(c("write", "copy", "move")),
      new_input = uncertain(c("read", "copy", "move")) || anyNA(inputs),
      new_delete = uncertain(c("delete", "move")),
      new_search = uncertain("read", search = TRUE),
      removed_output = uncertain("write"),
      broken_dependency = uncertain(c("read", "write")),
      invalid
    )
    if (code %in% c("removed_output", "broken_dependency")) {
      possible <- effect_paths(hits) %in% losses
      incomplete <- incomplete || any(possible)
      hits <- hits[!possible]
    }
    add(intent_evaluation(code, hits, incomplete))
  }
  if (!invalid && uncertain(c("write", "copy", "move")) && !any(vapply(results, function(x) {
    x$determination == "undetermined" &&
      x$code %in% c("missing_expected_output", "new_output", "new_writer", "removed_output")
  }, logical(1)))) {
    add(intent_evaluation("output_unresolved", list(), TRUE, "writer_path_unresolved"))
  }
  determination <- vapply(results, function(x) x$determination, "")
  list(
    hash = astr_hash(key_components(intent))[[1L]], scope = "static_candidates",
    on_undetermined = intent$on_undetermined,
    scripts = as.list(sort_keys(selected)), unparsed = invalid, unresolved = pending,
    unknown_calls = unknown, changes = delta, evaluations = results,
    violations = sum(determination == "holds"),
    undetermined = sum(determination == "undetermined")
  )
}
