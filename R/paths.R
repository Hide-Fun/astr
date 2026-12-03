relative_spec <- function(paths, label) {
  if (!is.character(paths) || anyNA(paths)) {
    stop(
      label,
      " must be a character vector without missing values.",
      call. = FALSE
    )
  }
  paths <- sub("^\\./", "", paths)
  paths <- sub("/+$", "", paths)
  bad <- !nzchar(paths) |
    grepl("^[/~]|^[A-Za-z]:|\\\\", paths) |
    grepl("(^|/)\\.\\.?(/|$)", paths)
  if (any(bad)) {
    stop(
      label,
      " must contain root-relative paths without '.' or '..' components.",
      call. = FALSE
    )
  }
  sort(unique(enc2utf8(paths)), method = "radix")
}

is_within <- function(path, root) {
  identical(path, root) || startsWith(path, paste0(root, "/"))
}

excluded_by <- function(path, exclude) {
  parts <- strsplit(path, "/", fixed = TRUE)[[1L]]
  if (".git" %in% parts) {
    return("git_metadata")
  }
  if (any(parts %in% c(".worktree", ".worktrees"))) {
    return("worktree")
  }
  for (item in exclude) {
    if (identical(path, item) || startsWith(path, paste0(item, "/"))) {
      return(item)
    }
  }
  NULL
}

literal_path <- function(
  expr,
  root,
  context,
  changed_wd,
  template = FALSE,
  reason = NULL
) {
  text <- if (is.null(expr)) {
    NULL
  } else {
    paste(deparse(expr, width.cutoff = 500L), collapse = "\n")
  }
  result <- list(
    expression = text,
    literal = NULL,
    resolution = "unresolved",
    anchored_path = NULL,
    base_directory = NULL,
    reason = reason
  )
  if (!is.null(reason)) {
    return(result)
  }
  if (!is.character(expr) || length(expr) != 1L || is.na(expr)) {
    result$reason <- "dynamic_path"
    return(result)
  }
  result$literal <- expr
  if (
    !nzchar(expr) ||
      grepl("^[A-Za-z][A-Za-z0-9+.-]*://|^~", expr) ||
      (.Platform$OS.type != "windows" && grepl("^[A-Za-z]:|^\\\\", expr))
  ) {
    result$reason <- "non_local_or_environment_path"
    return(result)
  }
  if (template && grepl("%", expr, fixed = TRUE)) {
    result$resolution <- "template"
    result$reason <- "filename_template"
    return(result)
  }
  result$resolution <- "literal"
  absolute <- grepl("^/|^[A-Za-z]:[/\\\\]|^\\\\\\\\", expr)
  if (absolute) {
    result$anchored_path <- expr
  } else if (changed_wd || "function" %in% context) {
    result$reason <- "working_directory_unresolved"
  } else {
    # Keep '..' and symlinks intact: this is an assumed base, not a realpath.
    result["anchored_path"] <- list(if (nzchar(root)) file.path(root, expr))
    result$base_directory <- root
  }
  result
}

new_path_result <- function(expr) {
  list(
    expression = if (is.null(expr)) {
      NULL
    } else {
      paste(deparse(expr, width.cutoff = 500L), collapse = "\n")
    },
    literal = if (is.character(expr) && length(expr) == 1L) expr else NULL,
    resolution = "unresolved",
    anchored_path = NULL,
    base_directory = NULL,
    reason = NULL,
    candidates = list(),
    unresolved = list()
  )
}

add_path_value <- function(path, value, state, template, limit) {
  issue <- function(reason) {
    item <- list(
      reason = reason,
      when = state$when,
      reachability = state$reachability
    )
    if (!any(vapply(path$unresolved, identical, logical(1), item))) {
      path$unresolved[[length(path$unresolved) + 1L]] <<- item
    }
  }
  for (reason in state$uncertainty) {
    issue(reason)
  }
  if (value$kind != "constant") {
    issue(value$reason %or% "non_atomic_value")
    return(path)
  }
  if (
    !is.character(value$value) ||
      length(value$value) != 1L ||
      is.na(value$value)
  ) {
    issue("non_scalar_path")
    return(path)
  }
  resolved <- literal_path(
    value$value,
    state$cwd %or% "",
    character(),
    is.null(state$cwd),
    template
  )
  candidate <- list(
    value = value$value,
    anchored_path = resolved$anchored_path,
    base_directory = resolved$base_directory,
    reason = resolved$reason,
    when = state$when,
    reachability = state$reachability
  )
  if (!any(vapply(path$candidates, identical, logical(1), candidate))) {
    if (length(path$candidates) < limit) {
      path$candidates[[length(path$candidates) + 1L]] <- candidate
    } else {
      issue("expansion_limit")
    }
  }
  if (!is.null(resolved$reason)) {
    issue(resolved$reason)
  }
  path
}

finish_path_result <- function(path) {
  if (length(path$unresolved)) {
    path$reason <- path$unresolved[[1L]]$reason
  }
  if (!length(path$candidates)) {
    return(path)
  }
  values <- unique(vapply(path$candidates, `[[`, "", "value"))
  if (length(path$unresolved)) {
    path$resolution <- if (
      all(vapply(
        path$unresolved,
        function(x) x$reason == "filename_template",
        logical(1)
      ))
    ) {
      "template"
    } else {
      "partial"
    }
  } else if (length(values) > 1L) {
    path$resolution <- "candidates"
  } else {
    path$resolution <- if (is.null(path$literal)) "resolved" else "literal"
    anchors <- unique(lapply(path$candidates, `[[`, "anchored_path"))
    bases <- unique(lapply(path$candidates, `[[`, "base_directory"))
    if (length(anchors) == 1L) {
      path["anchored_path"] <- anchors
    }
    if (length(bases) == 1L) path["base_directory"] <- bases
  }
  path
}
