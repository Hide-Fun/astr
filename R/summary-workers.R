# On Unix, processx and parallel's fork backend can compete for child
# exit notifications. Once processx is loaded, let it manage all of our
# workers. Use anonymous pipes so no listener or result files are needed.
send_summary_data <- function(value, send) {
  data <- serialize(value, NULL, xdr = FALSE)
  for (start in seq.int(1, length(data), by = 65536L)) {
    pending <- data[start:min(start + 65535L, length(data))]
    while (length(pending)) {
      before <- length(pending)
      pending <- send(pending)
      if (length(pending) == before) Sys.sleep(0.001)
    }
  }
  invisible(NULL)
}

collect_summaries <- function(process, count) {
  chunks <- list()
  while (process$is_incomplete_output() || process$is_incomplete_error()) {
    process$poll_io(-1L)
    if (process$is_incomplete_output()) {
      bytes <- process$read_output_bytes()
      if (length(bytes)) chunks[[length(chunks) + 1L]] <- bytes
    }
    if (process$is_incomplete_error()) cat(process$read_error(), file = stderr())
  }
  process$wait()
  if (!identical(process$get_exit_status(), 0L) || !length(chunks)) {
    stop("Static summary worker did not complete.", call. = FALSE)
  }
  result <- unserialize(do.call(c, chunks))
  if (!is.list(result) || length(result) != count) {
    stop("Incomplete static summary batch.", call. = FALSE)
  }
  result
}

isolated_summaries <- function(tasks, jobs, worker_args) {
  implementation <- runtime_implementation()
  assets <- if (implementation$type == "source") file.path(implementation$root, "inst") else implementation$root
  runner <- file.path(assets, "runner", "summary.R")
  groups <- split(seq_along(tasks), rep_len(seq_len(jobs), length(tasks)))
  processes <- vector("list", jobs)
  on.exit({
    for (process in processes) {
      if (!is.null(process) && process$is_alive()) {
        process$kill()
        process$wait()
      }
    }
  }, add = TRUE)
  env <- Sys.getenv()
  env[["R_TESTS"]] <- ""
  for (i in seq_along(groups)) {
    process <- processx::process$new(
      file.path(R.home("bin"), "Rscript"), c("--vanilla", runner),
      wd = tempdir(), env = env, stdin = "|", stdout = "|", stderr = "|"
    )
    processes[[i]] <- process
    send_summary_data(list(
      implementation = implementation, library_paths = .libPaths(),
      arguments = worker_args, tasks = tasks[groups[[i]]]
    ), process$write_input)
  }
  results <- vector("list", length(tasks))
  for (i in seq_along(groups)) {
    ids <- groups[[i]]
    results[ids] <- collect_summaries(processes[[i]], length(ids))
  }
  results
}
