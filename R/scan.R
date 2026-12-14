scan_project <- function(root, include, exclude) {
  files <- list()
  scripts <- character()
  # The reserved output directory is excluded even before its first use.
  exclusions <- if (".astr" %in% exclude) list(list(path = ".astr", rule = ".astr")) else list()
  diagnostics <- list()
  visit <- function(directory, prefix = "") {
    if (file.access(directory, 4L) != 0L) {
      diagnostics[[length(diagnostics) + 1L]] <<- diagnostic(
        "directory_unreadable",
        prefix,
        "Directory could not be listed."
      )
      return(invisible(NULL))
    }
    entries <- sort(
      enc2utf8(list.files(directory, all.files = TRUE, no.. = TRUE)),
      method = "radix"
    )
    if (!length(entries)) return(invisible(NULL))
    paths <- if (nzchar(prefix)) paste0(prefix, "/", entries) else entries
    rules <- lapply(paths, excluded_by, exclude)
    selected <- which(vapply(rules, is.null, logical(1)))
    positions <- match(seq_along(entries), selected)
    full_paths <- file.path(root, paths[selected])
    links <- Sys.readlink(full_paths)
    info <- file.info(full_paths, extra_cols = FALSE)
    for (j in seq_along(entries)) {
      name <- entries[[j]]
      relative <- paths[[j]]
      rule <- rules[[j]]
      if (identical(relative, ".astr") && identical(rule, ".astr")) {
        next
      }
      if (!is.null(rule)) {
        exclusions[[length(exclusions) + 1L]] <<- list(
          path = relative,
          rule = rule
        )
        next
      }
      p <- positions[[j]]
      full <- full_paths[[p]]
      link <- links[[p]]
      is_link <- !is.na(link) && nzchar(link)
      directory_entry <- isTRUE(info$isdir[[p]])
      if (directory_entry && !is_link) {
        visit(full, relative)
      } else {
        files[[length(files) + 1L]] <<- list(
          path = relative,
          type = if (is_link) "symlink" else "file",
          size = info$size[[p]],
          modified = as.numeric(info$mtime[[p]]),
          link_target = if (is_link) link else NULL
        )
        if (grepl("\\.[Rr]$", name) && !directory_entry) {
          scripts <<- c(scripts, relative)
        }
        if (is_link) {
          diagnostics[[length(diagnostics) + 1L]] <<- diagnostic(
            "symlink_not_followed",
            relative,
            "Symbolic links are inventoried but not traversed."
          )
        }
      }
    }
    invisible(NULL)
  }
  visit(root)
  for (path in include) {
    rule <- excluded_by(path, exclude)
    if (is.null(rule)) {
      scripts <- c(scripts, path)
    } else {
      exclusions[[length(exclusions) + 1L]] <- list(path = path, rule = rule)
    }
  }
  list(
    files = files,
    scripts = sort(unique(scripts), method = "radix"),
    exclusions = exclusions,
    diagnostics = diagnostics
  )
}
