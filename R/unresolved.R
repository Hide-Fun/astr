# Classify the evidence for a path, never its actual lifetime. A temporary
# candidate can still be a destructive operation and stays in every check.
path_hints <- function(tree, analyzed, symbols, limit) {
  if (!length(analyzed$io)) return(list())
  data <- tree$data
  scopes <- data$parent[is_function_token(data$token)]
  parent_of <- function(id) data$parent[[tree$row_by_id[[id]]]]
  scope <- function(id) {
    while (id > 0L && !id %in% scopes) id <- parent_of(id)
    id
  }
  # A guarded assignment still precedes a use in the same block (for
  # example, inside a loop). Never carry a branch-local alias outside it.
  dominates <- function(node, use) {
    block <- parent_of(node)
    if (block == 0L) return(TRUE)
    if (!is_call_named(tree$ast(block), "{")) return(FALSE)
    while (use > 0L && use != block) use <- parent_of(use)
    use == block
  }
  bindings <- split(symbols$bindings, vapply(symbols$bindings, function(x) x$name, ""))
  loops <- data$parent[data$token == "FOR"]
  hint <- function(kind, reason) list(category = kind, basis = reason)
  unknown <- hint("unknown", "insufficient_evidence")
  trace <- function(expr, id, depth = 0L) {
    budget <<- budget - 1L
    if (budget < 0L || missing(expr) || depth >= min(32L, limit) || is.null(expr)) return(unknown)
    recur <- function(x, node = id) {
      if (missing(x)) return(unknown)
      trace(x, node, depth + 1L)
    }
    if (is.character(expr) && length(expr) == 1L && !is.na(expr) && nzchar(expr)) {
      return(hint("persistent_candidate", "literal_path_component"))
    }
    if (is.symbol(expr)) {
      name <- as.character(expr)
      if (!nzchar(name)) return(unknown)
      parent <- id
      while (parent > 0L) {
        if (parent %in% loops) {
          loop <- tree$ast(parent)
          if (is_call_named(loop, "for") && identical(loop[[2L]], expr)) {
            seq <- loop[[3L]]
            if (is_call_named(seq, "list.files") && !"list.files" %in% tree$shadows &&
                isTRUE(as.list(seq)$full.names) && length(seq) > 1L) {
              directory <- as.list(seq)$path
              if (!is.null(directory)) return(recur(directory, parent))
              if (!nzchar((names(seq) %or% c("", ""))[[2L]])) return(recur(seq[[2L]], parent))
            }
            return(hint("runtime_dependent", "iteration_value"))
          }
        }
        if (parent %in% scopes) {
          fn <- tree$ast(parent)
          if (!is_call_named(fn, "function")) return(unknown)
          if (name %in% names(fn[[2L]])) return(hint("runtime_dependent", "function_argument"))
        }
        parent <- parent_of(parent)
      }
      sites <- bindings[[name]]
      owner <- scope(id)
      while (length(sites)) {
        local <- Filter(function(b) scope(b$node) == owner, sites)
        if (length(local)) {
          if (any(vapply(local, function(b) {
            x <- tree$ast(b$node)
            is_call_named(x, "<-") && is_call_named(x[[3L]], "commandArgs") &&
              b$location$end_line < tree$location(id)$line
          }, logical(1)))) return(hint("runtime_dependent", "commandArgs"))
          if (length(local) != 1L) return(unknown)
          b <- local[[1L]]
          x <- tree$ast(b$node)
          if (!dominates(b$node, id) || b$location$end_line >= tree$location(id)$line ||
              !is_call_named(x, "<-") || !identical(x[[2L]], expr)) return(unknown)
          return(recur(x[[3L]], b$node))
        }
        if (owner == 0L) break
        owner <- scope(parent_of(owner))
      }
      return(unknown)
    }
    if (!is.call(expr)) return(unknown)
    identity <- call_identity(expr[[1L]])
    op <- identity$name
    if (is.null(op) || (!is.null(identity$package) && identity$package != "base") ||
        (is.null(identity$package) && op %in% tree$shadows)) return(unknown)
    args <- as.list(expr)[-1L]
    if (op == "$") return(recur(expr[[2L]]))
    if (op == "tempdir") return(hint("temporary", "tempdir"))
    if (op == "tempfile") {
      matched <- match_io_arguments(expr, list(formals = c("pattern", "tmpdir", "fileext")))
      if (is.null(matched) || any(!nzchar(matched$names))) return(unknown)
      if (!"tmpdir" %in% matched$names) return(hint("temporary", "tempfile"))
      return(recur(matched$args[[match("tmpdir", matched$names)]]))
    }
    if (op %in% c("commandArgs", "Sys.getenv", "readline", "list.files", "dir", "Sys.glob", "unz")) {
      return(hint("runtime_dependent", op))
    }
    if (!length(args)) return(unknown)
    if (op == "dirname") {
      base <- recur(args[[1L]])
      if (base$category == "temporary") return(unknown)
      return(base)
    }
    if (op %in% c("normalizePath", "path.expand", "[[", "[")) return(recur(args[[1L]]))
    if (op %in% c("c", "file.path", "paste0", "paste") && length(args) <= limit) {
      if (op != "c") {
        first <- recur(args[[1L]])
        if (first$category == "temporary" && any(vapply(args[-1L], function(x)
            !missing(x) && is.character(x) && any(grepl("(^|/)[.][.](/|$)", x)), logical(1)))) return(unknown)
        if (first$category != "unknown") return(first)
      }
      values <- lapply(args, function(x) if (missing(x)) unknown else recur(x))
      if (op != "c") {
        for (v in values) if (v$category == "runtime_dependent") return(v)
        return(unknown)
      }
      if (length(unique(vapply(values, function(x) x$category, ""))) == 1L) return(values[[1L]])
      return(hint("mixed", "different_path_origins"))
    }
    # An unsupported helper can still depend on a callback parameter.
    for (name in unique(all.names(expr, functions = FALSE))) {
      if (!nzchar(name) || budget <= 0L) break
      value <- recur(as.name(name))
      if (value$category == "runtime_dependent") return(value)
    }
    unknown
  }
  result <- list()
  for (i in seq_along(analyzed$io)) {
    row <- analyzed$io[[i]]
    if (!length(row$path$unresolved) && !length(row$destination$unresolved)) next
    budget <- limit
    id <- analyzed$io_nodes[[i]]
    operands <- analyzed$path_expressions[[i]]
    value <- trace(operands$path, id)
    if (!is.null(row$destination)) {
      other <- trace(operands$destination, id)
      if (other$category != value$category) value <- hint("mixed", "source_and_destination")
    }
    result[[row$id]] <- value
  }
  result
}

classify_unresolved <- function(io, summaries, inference) {
  origins <- vapply(inference$specializations, function(x) x$origin, "")
  for (i in seq_along(io)) {
    x <- io[[i]]
    if (!length(x$path$unresolved) && !length(x$destination$unresolved)) next
    hint <- summaries[[x$script]]$hints[[x$id]] %or%
      list(category = "unknown", basis = "insufficient_evidence")
    if (x$id %in% origins && hint$category != "temporary") {
      hint <- list(category = "persistent_candidate", basis = "specialized_call")
    } else if (length(x$path$candidates) && hint$category == "unknown") {
      hint <- list(category = "persistent_candidate", basis = "partial_path")
    }
    io[[i]]$classification <- hint
  }
  io
}

category_counts <- function(items) {
  types <- c("persistent_candidate", "temporary", "runtime_dependent", "mixed", "unknown")
  categories <- vapply(items, function(x) x$classification$category %or% "unknown", "")
  stats::setNames(as.list(tabulate(match(categories, types), length(types))), types)
}
