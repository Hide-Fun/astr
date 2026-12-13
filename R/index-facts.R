# Build a small projection of the same static facts used by scan. It omits
# display text, traversal paths and info-only policy products. Labels define
# *recalculation* groups, never evidence that a script actually ran.
group_by_script <- function(records) {
  if (!length(records)) return(list())
  split(records, vapply(records, function(x) x$script, ""))
}

index_path_labels <- function(paths) {
  if (length(paths)) paste0("path:", paths) else character()
}

index_terms <- function(kind, values) {
  if (length(values)) paste0(kind, ":", values) else character()
}

# Directional lookups are separate from recomputation groups. A consumer
# of a shared input is not itself a producer of that input.
index_edges <- function(io, sources, definitions, references) {
  paths <- function(operation) {
    records <- Filter(function(x) x$operation == operation, io)
    hits <- Filter(function(x) x$role == operation && x$reachability == "potential",
                   index_flatten(records, "targets"))
    as.list(sort_keys(vapply(hits, function(x) x$path, "")))
  }
  calls <- Filter(function(x) x$kind == "call", references)
  list(
    reads = paths("read"), writes = paths("write"),
    sources = as.list(sort_keys(sources)),
    defines = as.list(vapply(definitions, function(x) x$key, "")),
    calls = as.list(sort_keys(vapply(calls, function(x) x$definitions[[1L]], "")))
  )
}

index_structures <- function(summary, levels, minimum) {
  structures <- list()
  for (def in summary$definitions) {
    structures[[length(structures) + 1L]] <- list(
      group = paste0("function:", def$content_hash), key = def$key,
      level = "content", kind = "function", location = def$location
    )
  }
  for (entity in summary$equivalence) {
    if (entity$kind == "block" && entity$token_count < minimum) next
    for (level in intersect(levels, names(entity$signatures))) {
      signature <- entity$signatures[[level]]
      if (is.null(signature)) next
      structures[[length(structures) + 1L]] <- list(
        group = paste(level, entity$kind, astr_hash(signature)[[1L]], sep = ":"),
        key = entity$key, level = level, kind = entity$kind, location = entity$location
      )
    }
  }
  structures
}

index_source_paths <- function(summary, root) {
  sites <- program_sources(summary$program)
  index_strings(lapply(sites, function(site) literal_source_path(site$node, root)))
}

index_io_paths <- function(record) {
  index_strings(lapply(c(record$path$candidates, record$destination$candidates),
                       function(x) x$anchored_path))
}

index_labels <- function(session, facts) {
  scripts <- vapply(facts$scripts, function(s) s$path, "")
  per_script <- group_by_script(facts$io)
  watch <- stats::setNames(lapply(scripts, function(script) {
    summary <- facts$summaries[[script]]
    sort_keys(c(
      facts$inference$watch[[script]], index_source_paths(summary, session$root),
      index_strings(lapply(per_script[[script]], index_io_paths))
    ))
  }), scripts)
  probes <- index_probes(sort_keys(index_strings(watch)), session$root)
  structures <- lapply(facts$summaries, index_structures, levels = session$levels,
                       minimum = session$parameters$min_block_tokens)
  labels <- stats::setNames(lapply(scripts, function(script) {
    summary <- facts$summaries[[script]]
    paths <- watch[[script]]
    known <- vapply(probes[paths], function(x) x$key, "")
    # All bindings that can affect a project-wide symbol warning must
    # meet here, even if the two definitions have no file edge.
    bindings <- Filter(function(x) is.null(x$scope) || !is.null(x$definition), summary$symbols$bindings)
    symbols <- sort_keys(c(index_strings(lapply(summary$definitions, function(x) x$name)),
                           vapply(bindings, function(x) x$name, "")))
    groups <- vapply(structures[[script]], function(x) x$group, "")
    sort_keys(c(
      index_path_labels(c(file.path(session$root, script), paths, known)),
      if (length(symbols)) paste0("name:", symbols),
      if (length(groups)) paste0("structure:", groups)
    ))
  }), scripts)
  list(labels = labels, structures = structures, watch = watch, probes = probes)
}

# Transfers and deletions are potential effects. They must never become
# confirmed producers in the ordinary file graph.
index_io <- function(io, probes, unresolved, symbols, owner) {
  targets <- function(path, role) {
    if (is.null(path)) return(list())
    hits <- lapply(path$candidates, function(candidate) {
      if (is.null(candidate$anchored_path) || !is.null(candidate$reason)) return(NULL)
      physical <- probes[[candidate$anchored_path]]
      if (is.null(physical) || startsWith(physical$key, "unresolved:")) {
        unresolved <<- TRUE
        return(NULL)
      }
      list(path = physical$key, raw = candidate$anchored_path, role = role,
           reachability = candidate$reachability)
    })
    unique(Filter(Negate(is.null), hits))
  }
  role <- if (io$resource == "search") "search" else switch(io$operation,
    copy = "read", move = "read", io$operation
  )
  touches <- c(targets(io$path, role), targets(io$destination, "write"))
  if (io$operation == "move") touches <- c(touches, targets(io$path, "delete"))
  record <- io[c("id", "key", "identity_group", "content_hash", "script", "operation",
                 "resource", "rule", "location")]
  record$targets <- touches
  record$unresolved <- unresolved
  if (unresolved) {
    record$classification <- io$classification %or% list(category = "unknown", basis = "identity_unresolved")
    alternatives <- c(io$path$unresolved, io$destination$unresolved,
                      io$path$candidates, io$destination$candidates)
    record$potential <- !length(alternatives) || any(vapply(alternatives, function(x) {
      x$reachability == "potential"
    }, logical(1)))
    record$reasons <- as.list(sort_keys(c(
      io$path$reason, io$destination$reason,
      index_strings(lapply(c(io$path$unresolved, io$destination$unresolved), function(x) x$reason))
    )))
    if (!length(record$reasons)) record$reasons <- list("identity_unresolved")
    record$symbols <- as.list(symbols %or% character())
  }
  record$owner <- owner
  record
}

# Stable keys survive a partial rejoin. Numeric file, dependency and
# finding IDs are local to the full audit and must not cross this boundary.
index_projection <- function(session, facts, links, warnings_only = TRUE) {
  relationships <- build_dependency_graph(facts$io, facts$scripts, session$root,
                                          session$policy$data, facts$diagnostics, warnings_only)
  warnings <- Filter(function(x) x$severity == "warning", c(relationships$findings, facts$findings))
  warnings <- lapply(warnings, function(x) {
    fields <- c("key", "code", "severity", "determination", "scripts", "io_ids",
                "definition_keys", "blocking", "resolves_with")
    row <- x[intersect(fields, names(x))]
    # A pointer to a file ID is not valid outside a full audit.
    if (isTRUE(startsWith(row$resolves_with$pointer %or% "", "/graph/files/"))) {
      row$resolves_with$pointer <- "/graph/files"
    }
    row
  })
  warnings <- warnings[order(enc2utf8(vapply(warnings, function(x) x$key, "")), method = "radix")]
  definitions <- group_by_script(facts$definitions)
  calls <- group_by_script(Filter(function(x) length(x$definitions) == 1L, facts$symbols$references))
  sources <- group_by_script(facts$symbols$source_links)
  io <- group_by_script(facts$io)
  diagnostics <- group_by_script(Filter(function(x) !is.null(x$script), facts$diagnostics))
  owners <- context_owner_index(facts)
  graph <- relationships$graph
  source_edges <- Filter(function(x) !is.null(x$source_script), graph$dependencies)
  imported <- list()
  if (length(source_edges)) {
    readers <- vapply(source_edges, function(x) {
      graph$accesses[[as.integer(substring(x$reader, 8L))]]$script
    }, "")
    imported <- split(vapply(source_edges, function(x) x$source_script, ""), readers)
  }
  unresolved <- index_strings(relationships$graph$unresolved_io_ids)
  scripts <- vapply(facts$scripts, function(x) x$path, "")
  parts <- stats::setNames(lapply(facts$scripts, function(s) {
    path <- s$path
    summary <- facts$summaries[[path]]
    issues <- diagnostics[[path]]
    codes <- vapply(issues, function(x) x$code, "")
    # Keep an identity for unknown calls as well as counts. Replacing
    # one unknown call by another must not appear to leave risk unchanged.
    unknown <- issues[codes %in% c("unsupported_call", "shadowed_function", "pipe_unsupported",
                                  "launch_binding_conflict", "expansion_limit", "parse_error",
                                  "file_unreadable", "source_not_followed", "source_not_available",
                                  "source_excluded")]
    signatures <- vapply(unknown, function(x) key_components(x$code, x$expression), "")
    routes <- Filter(function(r) identical(r$script, path), facts$inference$routes)
    children <- index_strings(lapply(routes, function(r) r$target))
    records <- lapply(io[[path]], function(record) {
      index_io(record, links$probes, record$id %in% unresolved,
               summary$operands[[record$id]], owners[[record$id]])
    })
    list(
      script = s, labels = as.list(links$labels[[path]]), watch = as.list(links$watch[[path]]),
      definitions = definitions[[path]] %or% list(),
      structures = links$structures[[path]] %or% list(),
      calls = lapply(calls[[path]], function(x) list(
        definition = x$definitions[[1L]], scope = x$scope, kind = x$kind, location = x$location
      )),
      sources = lapply(sources[[path]], function(x) x[c("target", "reason", "location")]),
      io = records,
      routes = routes, edges = index_edges(records, union(imported[[path]], children), definitions[[path]], calls[[path]]),
      diagnostics = length(issues), unknown = as.list(astr_hash(signatures))
    )
  }), scripts)
  list(contract = index_contract(session), listed = as.list(session$inventory$scripts),
       parts = parts, warnings = warnings, probes = links$probes, reverse = index_reverse(parts))
}

index_as_audit <- function(session, snapshot, metadata = list()) {
  list(inputs = session$inputs, findings = snapshot$warnings, meta = metadata,
       io = index_flatten(snapshot$parts, "io"), definitions = index_flatten(snapshot$parts, "definitions"))
}

index_relative <- function(path, root) policy_project_path(path, root) %or% path

index_changes <- function(diff, root) {
  list(scripts = as.list(diff$scripts),
       paths = as.list(sort_keys(vapply(diff$paths, index_relative, "", root = root, USE.NAMES = FALSE))))
}
