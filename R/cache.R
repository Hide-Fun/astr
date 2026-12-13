# Increment when changes invalidate existing file summaries.
.astr_summary_version <- 26L

new_summary_cache <- function(directory, limit, rules_hash, parameters) {
  context <- key_components(
    .astr_version, .astr_audit_schema, .astr_key_version, .astr_summary_version, rules_hash, parameters,
    as.character(getRversion()), Sys.info()[["sysname"]]
  )
  list(
    directory = file.path(directory, "astr-summaries-v1"), limit = limit,
    context = astr_hash(context)[[1L]]
  )
}

cached_script_summary <- function(input, rule_index, limit, cache, levels = character()) {
  compute <- function() summarize_script(input, rule_index, limit, levels)
  md5 <- input$script$md5
  if (is.null(cache) || is.null(md5) || is.na(md5)) {
    return(list(summary = compute(), cache_status = "uncached"))
  }
  directory <- file.path(cache$directory, cache$context, input$script$path)
  file <- file.path(directory, paste0(md5, ".rds"))
  corrupt <- FALSE
  if (file.exists(file)) {
    cached <- tryCatch(suppressWarnings(readRDS(file)), error = function(e) NULL)
    if (is.list(cached) &&
        identical(cached$context, cache$context) &&
        is.list(cached$summary) &&
        identical(cached$summary$script$path, input$script$path) &&
        identical(cached$summary$script$md5, md5) &&
        is.character(cached$summary$shadows) &&
        all(vapply(cached$summary[c("io", "definitions", "program", "symbols", "diagnostics", "equivalence")], is.list, logical(1)))) {
      return(list(summary = cached$summary, cache_status = "hit"))
    }
    corrupt <- TRUE
  }
  # A source edit between reading the bytes and hashing the filename must
  # never populate an entry under the other revision's hash.
  observed <- astr_hash(list(input$bytes))[[1L]]
  if (!identical(observed, md5)) {
    input$script$md5 <- observed
    return(list(summary = compute(), cache_status = "source_changed"))
  }
  summary <- compute()
  saved <- tryCatch({
    physical <- inspect_graph_path(directory, cache$directory)
    if (physical$identity == "unresolved" || !identical(physical$match_path, directory)) {
      stop("The summary directory is not a local cache path.")
    }
    if (!dir.exists(directory)) {
      dir.create(directory, recursive = TRUE, showWarnings = FALSE)
    }
    temporary <- tempfile(".summary-", tmpdir = directory)
    on.exit(unlink(temporary), add = TRUE)
    saveRDS(list(context = cache$context, summary = summary), temporary, compress = FALSE)
    suppressWarnings(file.rename(temporary, file))
  }, error = function(e) FALSE)
  list(
    summary = summary,
    cache_status = if (corrupt) "corrupt" else if (saved) "miss" else "write_failed"
  )
}

prune_summary_cache <- function(cache) {
  files <- list.files(
    cache$directory, pattern = "^[a-f0-9]{32}[.]rds$", recursive = TRUE,
    full.names = TRUE
  )
  if (length(files) <= cache$limit) {
    return(invisible(NULL))
  }
  physical <- normalizePath(files, winslash = "/", mustWork = FALSE)
  links <- Sys.readlink(files)
  files <- files[files == physical & (is.na(links) | !nzchar(links))]
  if (length(files) <= cache$limit) {
    return(invisible(NULL))
  }
  modified <- file.info(files)$mtime
  newest <- order(-as.numeric(modified), enc2utf8(files), na.last = TRUE, method = "radix")
  unlink(files[newest[-seq_len(cache$limit)]])
  invisible(NULL)
}

make_summary_worker <- function(root, rule_index, limit, cache, levels = character(), spec = NULL) {
  force(root)
  force(rule_index)
  force(limit)
  force(cache)
  force(levels)
  force(spec)
  launch_index <- rule_index
  if (length(spec$wrappers)) {
    launch_index <- index_io_rules(c(rule_index$rules, spec$wrappers))
  }
  function(relative) {
    input <- read_script_input(relative, root)
    input$root <- root
    input$launch <- spec$profiles[[relative]]
    index <- if (is.null(input$launch)) rule_index else launch_index
    cached_script_summary(input, index, limit, cache, levels)
  }
}

summary_jobs <- function(jobs) {
  if (!is.numeric(jobs) || length(jobs) != 1L || !is.finite(jobs) ||
      jobs < 1L || jobs > .Machine$integer.max || jobs != floor(jobs)) {
    stop("jobs must be a positive integer.", call. = FALSE)
  }
  as.integer(jobs)
}

summary_cache_option <- function(options, default = NULL) {
  cache <- options[["--cache"]]
  if (isTRUE(options[["--no-cache"]])) {
    if (!is.null(cache)) stop("Use only one of --cache and --no-cache.", call. = FALSE)
    return(NULL)
  }
  cache %or% default
}

# A change to a caller should not invalidate other callers that happen to
# import the same library. Key each entry by its actual inference inputs,
# including joined I/O (which can reflect transitive dependencies).
cached_inference <- function(summaries, links, io, session) {
  cache <- session$cache_config
  entries <- names(Filter(function(x) !is.null(x$entry), summaries))
  if (is.null(cache) || !length(entries) ||
      any(vapply(summaries, function(x) x$script$status != "parsed", logical(1)))) {
    return(infer_project(summaries, links, io, session))
  }
  scripts <- vapply(io, function(x) x$script, "")
  imports <- group_by_script(links)
  reports <- list()
  updated <- io
  trees <- new.env(parent = emptyenv())
  for (entry in entries) {
    sources <- unname(imports[[entry]] %or% list())
    used <- unique(c(entry, index_strings(lapply(sources, function(x) x$target))))
    rows <- which(scripts %in% used)
    local <- io[rows]
    key <- astr_hash(key_components("entry", cache$context, session$inventory$scripts,
      lapply(summaries[used], function(x) x$script[c("path", "md5")]), sources, local))[[1L]]
    result <- cache_entry(cache, key, function() {
      analysis <- infer_project(summaries, sources, local, session, entry, trees)
      # Imported records remain owned by the original script. Keep only
      # this entry's revised paths and the new call-site records.
      analysis$io <- Filter(function(x) x$script == entry, analysis$io)
      analysis
    })
    original <- which(scripts == entry)
    updated[original] <- result$io[seq_along(original)]
    if (length(result$io) > length(original)) {
      updated <- c(updated, utils::tail(result$io, length(result$io) - length(original)))
    }
    reports[[length(reports) + 1L]] <- result$report
  }
  report <- list()
  for (name in names(reports[[1L]])) {
    report[[name]] <- do.call(c, lapply(reports, function(r) r[[name]])) %or% list()
  }
  list(io = updated, report = report)
}

cache_entry <- function(cache, key, compute) {
  directory <- file.path(cache$directory, cache$context)
  file <- file.path(directory, paste0(key, ".rds"))
  if (file.exists(file)) {
    hit <- tryCatch({
      saved <- suppressWarnings(readRDS(file))
      if (identical(saved$key, key) && is.list(saved$result$report) &&
          is.list(saved$result$io) && is.character(saved$paths) &&
          identical(saved$present, file.exists(saved$paths))) saved$result
    }, error = function(e) NULL)
    if (!is.null(hit)) return(hit)
  }
  result <- compute()
  if (!dir.exists(directory) || length(result$report$failures)) return(result)
  paths <- index_strings(result$report$watch)
  tryCatch({
    physical <- inspect_graph_path(directory, cache$directory)
    if (!identical(physical$match_path, directory)) return(result)
    tmp <- tempfile(".inference-", tmpdir = directory)
    on.exit(unlink(tmp), add = TRUE)
    saveRDS(list(key = key, result = result, paths = paths, present = file.exists(paths)),
            tmp, compress = FALSE)
    suppressWarnings(file.rename(tmp, file))
  }, error = function(e) NULL)
  result
}
