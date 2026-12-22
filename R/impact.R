impact_node <- function(type, key) {
  id <- key_components(type, key)
  if (nchar(id, type = "bytes") > 10000L) paste0("md5:", astr_hash(id)[[1L]]) else id
}

build_traversal_index <- function(audit, definition_io) {
  nodes <- new.env(parent = emptyenv())
  edge_list <- list()
  add_node <- function(type, key) {
    id <- impact_node(type, key)
    assign(id, list(id = id, type = type, key = key), nodes)
    id
  }
  add_edge <- function(type, from, to, evidence) {
    edge_list[[length(edge_list) + 1L]] <<- list(
      key = key_components(type, from, to, evidence),
      type = type, from = from, to = to, evidence = evidence
    )
  }
  by <- function(records, field) {
    stats::setNames(records, vapply(records, `[[`, "", field))
  }
  script_nodes <- stats::setNames(
    vapply(audit$scripts, function(x) add_node("script", x$key), ""),
    vapply(audit$scripts, `[[`, "", "path")
  )
  io <- by(audit$io, "id")
  accesses <- by(audit$graph$accesses, "id")
  files <- by(audit$graph$files, "id")
  for (file in files) add_node("file", file$key)
  for (definition in audit$definitions) {
    id <- add_node("definition", definition$key)
    add_edge("definition_in_script", id, script_nodes[[definition$script]], definition$key)
  }
  for (record in io) {
    id <- add_node("io", record$key)
    script <- script_nodes[[record$script]]
    # Deferred and inactive IO is still a valid selection, but does not
    # establish a path from the script to a file.
    if (record$operation == "write") {
      add_edge("script_writes", script, id, record$key)
    } else if (record$operation == "read") {
      add_edge("script_reads", id, script, record$key)
    }
    owner <- definition_io[[record$id]]
    if (!is.null(owner)) {
      definition <- impact_node("definition", owner)
      if (record$operation == "write") {
        add_edge("definition_writes", definition, id, record$key)
      } else if (record$operation == "read") {
        add_edge("definition_reads", id, definition, record$key)
      }
    }
  }
  for (access in accesses) {
    if (!isTRUE(access$contributes)) next
    record <- io[[access$io_id]]
    id <- impact_node("io", record$key)
    file <- impact_node("file", files[[access$file_id]]$key)
    if (access$operation == "write") {
      add_edge("writes_file", id, file, record$key)
    } else {
      add_edge("reads_file", file, id, record$key)
    }
  }
  for (dependency in audit$graph$dependencies) {
    if (is.null(dependency$source_script)) next
    record <- io[[accesses[[dependency$reader]]$io_id]]
    add_edge("sources_script", script_nodes[[dependency$source_script]],
      impact_node("io", record$key), record$key
    )
  }
  for (reference in audit$symbols$references) {
    if (reference$kind != "call" || length(reference$definitions) != 1L) next
    callee <- impact_node("definition", reference$definitions[[1L]])
    caller <- if (is.null(reference$scope)) script_nodes[[reference$script]] else {
      impact_node("definition", reference$scope)
    }
    add_edge("calls_definition", callee, caller, reference$key)
  }
  keys <- enc2utf8(vapply(edge_list, `[[`, "", "key"))
  ordered <- order(keys, method = "radix")
  edges <- edge_list[ordered[!duplicated(keys[ordered])]]
  from <- vapply(edges, `[[`, "", "from")
  to <- vapply(edges, `[[`, "", "to")
  unresolved <- io[unlist(audit$graph$unresolved_io_ids, use.names = FALSE)]
  adjacency <- function(keys) {
    groups <- split(seq_along(keys), keys)
    lapply(groups[sort_keys(names(groups))], as.list)
  }
  list(
    nodes = unname(mget(ls(nodes, all.names = TRUE, sorted = FALSE) |> sort_keys(),
                        nodes, inherits = FALSE)),
    edges = edges, downstream = adjacency(from), upstream = adjacency(to),
    unresolved = as.list(sort_keys(vapply(unresolved, function(x) {
      impact_node("io", x$key)
    }, ""))),
    definition_io = definition_io
  )
}

impact_graph <- function(audit, context = FALSE) {
  index <- audit$traversal %or% build_traversal_index(audit, context_owner_index(audit))
  nodes <- index$nodes
  names(nodes) <- vapply(nodes, `[[`, "", "id")
  index$nodes <- list2env(nodes, parent = emptyenv())
  index$upstream <- list2env(index$upstream, parent = emptyenv())
  index$downstream <- list2env(index$downstream, parent = emptyenv())
  index$excluded_edge_types <- if (context) {
    "definition_in_script"
  } else {
    c("definition_reads", "definition_writes")
  }
  index
}

traversal_edges <- function(graph, nodes, direction) {
  ids <- as.integer(unlist(
    mget(nodes, graph[[direction]], ifnotfound = list(NULL), inherits = FALSE),
    use.names = FALSE
  ))
  allowed <- !vapply(graph$edges[ids], function(edge) edge$type %in% graph$excluded_edge_types, logical(1))
  ids[allowed]
}

impact_block <- function(version, code, kind, request = NULL, node = NULL) {
  list(version = version, request = request, node = node,
    blocking = list(list(kind = kind, reason = code))
  )
}

impact_seeds <- function(audit, requests, version) {
  seeds <- character()
  boundary <- list()
  if (!length(requests)) return(list(nodes = seeds, boundary = boundary))
  if (is.null(audit)) {
    return(list(nodes = seeds, boundary = lapply(requests, function(request) {
      impact_block(version, "base_audit_required", "identity_unresolved", request)
    })))
  }
  by_script <- function(records) split(records, vapply(records, `[[`, "", "script"))
  definitions <- by_script(audit$definitions)
  operations <- by_script(audit$io)
  scripts <- stats::setNames(audit$scripts, vapply(audit$scripts, `[[`, "", "path"))
  for (request in requests) {
    script <- scripts[[request$file]]
    if (is.null(script) || script$status != "parsed") {
      boundary <- c(boundary, list(impact_block(
        version, if (is.null(script)) "script_not_in_audit" else "script_not_parsed",
        if (is.null(script)) "identity_unresolved" else "unsupported_syntax", request
      )))
      next
    }
    overlap <- function(records) {
      Filter(function(record) {
        record$location$line <= request$end && record$location$end_line >= request$start
      }, records)
    }
    found <- character()
    if (!is.null(request$start)) {
      found <- c(
        vapply(overlap(operations[[request$file]]), function(x) impact_node("io", x$key), ""),
        vapply(overlap(definitions[[request$file]]), function(x) impact_node("definition", x$key), "")
      )
    }
    seeds <- c(seeds, if (length(found)) found else impact_node("script", script$key))
  }
  list(nodes = sort_keys(seeds), boundary = boundary)
}

walk_impact <- function(graph, seeds, direction, limit, version, with_paths = TRUE) {
  if (!length(seeds)) return(list(reached = list(), boundary = list(), cutoffs = list()))
  destination <- if (direction == "downstream") "to" else "from"
  origin <- if (direction == "downstream") "from" else "to"
  previous <- new.env(parent = emptyenv())
  for (seed in seeds) assign(seed, list(depth = 0L), previous)
  reached <- character(length(graph$nodes))
  used <- length(seeds)
  reached[seq_len(used)] <- seeds
  frontier <- seeds
  depth <- 0L
  while (length(frontier) && depth < limit) {
    edges <- traversal_edges(graph, frontier, direction)
    if (depth == 0L) edges <- sort(edges, method = "radix")
    depth <- depth + 1L
    next_frontier <- character(length(edges))
    discovered <- 0L
    for (edge_id in edges) {
      edge <- graph$edges[[edge_id]]
      node <- edge[[destination]]
      if (exists(node, previous, inherits = FALSE)) next
      assign(node, list(depth = depth, link = edge_id, parent = edge[[origin]]), previous)
      discovered <- discovered + 1L
      next_frontier[[discovered]] <- node
    }
    frontier <- next_frontier[seq_len(discovered)]
    reached[used + seq_len(discovered)] <- frontier
    used <- used + discovered
  }
  # Inspect the final layer without visiting any nodes beyond the limit.
  cutoffs <- list()
  if (length(frontier)) {
    edges <- graph$edges[traversal_edges(graph, frontier, direction)]
    unseen <- !vapply(edges, function(edge) {
      exists(edge[[destination]], previous, inherits = FALSE)
    }, logical(1))
    ids <- sort_keys(vapply(edges[unseen], `[[`, "", origin))
    cutoffs <- unname(mget(ids, graph$nodes, inherits = FALSE))
  }
  reached <- reached[seq_len(used)]
  boundary <- lapply(intersect(reached, unlist(graph$unresolved, use.names = FALSE)), function(id) {
    node <- get(id, graph$nodes, inherits = FALSE)
    impact_block(version, "unresolved_io", "unresolved_path", node = node)
  })
  results <- lapply(reached, function(id) {
    node <- get(id, graph$nodes, inherits = FALSE)
    state <- get(id, previous, inherits = FALSE)
    if (!with_paths) return(c(node, list(depth = state$depth)))
    via <- vector("list", state$depth)
    cursor <- state
    for (i in rev(seq_len(state$depth))) {
      via[[i]] <- graph$edges[[cursor$link]]
      cursor <- get(cursor$parent, previous, inherits = FALSE)
    }
    c(node, list(depth = state$depth, via = via))
  })
  list(reached = results, boundary = boundary, cutoffs = cutoffs)
}

parse_impact_ranges <- function(ranges) {
  lapply(ranges, function(range) {
    matches <- regmatches(range, regexec("^(.+):([1-9][0-9]*)(-([1-9][0-9]*))?$", range))[[1L]]
    if (!length(matches)) stop("Expected a range written as file:start-end.", call. = FALSE)
    first <- suppressWarnings(as.integer(matches[[3L]]))
    last <- if (nzchar(matches[[5L]])) suppressWarnings(as.integer(matches[[5L]])) else first
    if (is.na(first) || is.na(last) || last < first) {
      stop("Invalid impact line range: ", range, call. = FALSE)
    }
    list(file = matches[[2L]], start = first, end = last)
  })
}

#' Trace the influence of changed source lines
#'
#' @param audit A saved head audit JSON path or audit list.
#' @param ranges Changed head line ranges, as \code{file:start-end}.
#' @param diff Character vector containing a unified diff.
#' @param base_audit Optional saved base audit or list, for deleted and renamed lines.
#' @param depth Maximum number of graph edges to follow in each direction.
#' @returns A list with reached entities, path evidence and unresolved boundaries.
#'   Each version's \code{depth_cutoffs} lists downstream and upstream nodes
#'   at the depth limit with an edge to an unvisited node in that direction.
#'   Empty lists describe only the graph recorded in the audit.
#' @export
impact_audit <- function(audit, ranges = character(), diff = NULL, base_audit = NULL, depth = 20L) {
  if (!is.numeric(depth) || length(depth) != 1L || !is.finite(depth) ||
      depth < 0L || depth > .Machine$integer.max || depth != floor(depth)) {
    stop("depth must be a nonnegative integer.", call. = FALSE)
  }
  if (!is.null(diff) && length(ranges)) {
    stop("Supply line ranges or a unified diff.", call. = FALSE)
  }
  if (is.character(audit)) audit <- read_saved_audit(audit)
  if (is.character(base_audit)) base_audit <- read_saved_audit(base_audit)
  if (!identical(audit$schema_version, .astr_audit_schema) ||
      (!is.null(base_audit) && !identical(base_audit$schema_version, .astr_audit_schema))) {
    stop("impact requires audit schema ", .astr_audit_schema, ".", call. = FALSE)
  }
  requests <- if (is.null(diff)) list(head = parse_impact_ranges(ranges), base = list()) else {
    parse_impact_diff(diff)
  }
  audits <- list(base = base_audit, head = audit)
  versions <- list()
  boundary <- list()
  for (version in names(audits)) {
    report <- audits[[version]]
    seeds <- impact_seeds(report, requests[[version]], version)
    boundary <- c(boundary, seeds$boundary)
    if (!length(seeds$nodes)) next
    graph <- impact_graph(report)
    downstream <- walk_impact(graph, seeds$nodes, "downstream", as.integer(depth), version)
    upstream <- walk_impact(graph, seeds$nodes, "upstream", as.integer(depth), version)
    versions[[length(versions) + 1L]] <- list(
      version = version, requests = requests[[version]],
      downstream = downstream$reached, upstream = upstream$reached,
      depth_cutoffs = list(downstream = downstream$cutoffs, upstream = upstream$cutoffs)
    )
    boundary <- c(boundary, downstream$boundary, upstream$boundary)
  }
  list(
    schema_version = .astr_audit_schema, type = "audit_impact",
    inputs = list(parameters = list(depth = as.integer(depth))),
    versions = versions, boundary = unique(boundary)
  )
}
