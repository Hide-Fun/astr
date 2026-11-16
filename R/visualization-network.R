visualization_network <- function(runs, operations) {
  nodes <- lapply(runs, function(run) {
    list(
      id = paste0("run:", run$id),
      kind = "script",
      runId = run$id,
      path = run$script,
      scope = "workspace",
      resolved = TRUE
    )
  })
  entry_ids <- vapply(nodes, `[[`, "", "id")
  script_index <- structure(
    as.list(entry_ids),
    names = vapply(nodes, `[[`, "", "path")
  )
  script_node <- function(path) {
    id <- script_index[[path]]
    if (is.null(id)) {
      id <- paste0("source:", path)
      script_index[[path]] <<- id
      nodes[[length(nodes) + 1L]] <<- list(
        id = id,
        kind = "script",
        runId = NULL,
        path = path,
        scope = "workspace",
        resolved = TRUE
      )
    }
    id
  }
  edges <- list()
  file_index <- edge_index <- list()
  for (op in operations) {
    script_id <- script_node(op$script)
    workspace_code <- op$resource == "code" &&
      op$scope == "workspace" && isTRUE(op$resolved) &&
      !identical(op$script, op$path) && is.null(excluded_by(op$path, ".astr"))
    key <- if (isTRUE(op$resolved)) {
      paste(op$scope, op$path, sep = "\n")
    } else {
      paste0("unresolved:", op$id)
    }
    file_id <- if (workspace_code) script_node(op$path) else file_index[[key]]
    if (is.null(file_id)) {
      file_id <- paste0("file:", length(file_index) + 1L)
      file_index[[key]] <- file_id
      nodes[[length(nodes) + 1L]] <- list(
        id = file_id,
        kind = "file",
        runId = NULL,
        path = op$path,
        scope = op$scope,
        resolved = isTRUE(op$resolved)
      )
    }
    kind <- if (op$counted) {
      op$action
    } else if (op$effect == "stream_open") {
      "stream"
    } else {
      "device"
    }
    edge_key <- paste(script_id, file_id, kind, op$resource, sep = "\n")
    index <- edge_index[[edge_key]]
    uncertain <- !identical(op$status, "returned") ||
      !isTRUE(op$resolved) ||
      !op$counted
    if (is.null(index)) {
      index <- length(edges) + 1L
      edge_index[[edge_key]] <- index
      edges[[index]] <- list(
        id = paste0("access:", index),
        scriptId = script_id,
        fileId = file_id,
        from = if (op$action == "read") file_id else script_id,
        to = if (op$action == "read") script_id else file_id,
        kind = kind,
        resource = op$resource,
        uncertain = uncertain,
        operationIds = list(op$id)
      )
    } else {
      edges[[index]]$operationIds <- c(edges[[index]]$operationIds, list(op$id))
      edges[[index]]$uncertain <- edges[[index]]$uncertain || uncertain
    }
  }
  layouts <- list()
  node_index <- nodes
  names(node_index) <- vapply(nodes, `[[`, "", "id")
  for (external in c(FALSE, TRUE)) {
    for (code in c(FALSE, TRUE)) {
      selected_edges <- Filter(
        function(edge) {
          (code || edge$resource != "code") &&
            (external || node_index[[edge$fileId]]$scope != "external")
        },
        edges
      )
      ids <- unique(c(
        entry_ids,
        vapply(selected_edges, `[[`, "", "from"),
        vapply(selected_edges, `[[`, "", "to")
      ))
      key <- paste(
        if (external) "all" else "workspace",
        if (code) "all" else "data",
        sep = "-"
      )
      layouts[[key]] <- network_positions(ids, selected_edges)
    }
  }
  list(nodes = nodes, edges = edges, layouts = layouts)
}

network_positions <- function(ids, edges) {
  if (!length(ids)) {
    return(list())
  }
  pairs <- data.frame(
    from = vapply(edges, `[[`, "", "from"),
    to = vapply(edges, `[[`, "", "to")
  )
  graph <- igraph::graph_from_data_frame(
    pairs,
    directed = TRUE,
    vertices = data.frame(name = ids)
  )
  components <- split(ids, igraph::components(graph, mode = "weak")$membership)
  components <- components[order(
    -lengths(components),
    names(components),
    method = "radix"
  )]
  blocks <- lapply(components, function(component) {
    subgraph <- igraph::induced_subgraph(graph, component)
    layout <- if (length(component) == 1L) {
      matrix(c(0, 0), nrow = 1L)
    } else {
      igraph::layout_with_sugiyama(subgraph, maxiter = 50)$layout
    }
    # Keep the flow left to right, wrapping wide fan-outs within each layer.
    x <- y <- numeric(length(component))
    left <- 0
    row_limit <- ceiling(sqrt(length(component) * 3))
    for (layer in sort(unique(layout[, 2L]), decreasing = TRUE)) {
      members <- which(layout[, 2L] == layer)
      members <- members[order(layout[members, 1L], method = "radix")]
      rows <- min(length(members), row_limit)
      index <- seq_along(members) - 1L
      x[members] <- left + (index %/% rows) * 250
      y[members] <- ((index %% rows) - (rows - 1L) / 2) * 90
      left <- left + ceiling(length(members) / rows) * 250 + 60
    }
    y <- y - min(y)
    list(
      ids = igraph::V(subgraph)$name,
      x = x,
      y = y,
      width = max(x) + 220,
      height = max(y) + 64
    )
  })
  row_width <- max(1120, vapply(blocks, `[[`, 0, "width"))
  left <- top <- row_height <- 0
  positions <- list()
  for (block in blocks) {
    if (left > 0 && left + block$width > row_width) {
      top <- top + row_height + 70
      left <- row_height <- 0
    }
    for (i in seq_along(block$ids)) {
      positions[[length(positions) + 1L]] <- list(
        id = block$ids[[i]],
        x = left + block$x[[i]] + 110,
        y = top + block$y[[i]] + 32
      )
    }
    left <- left + block$width + 60
    row_height <- max(row_height, block$height)
  }
  positions
}
