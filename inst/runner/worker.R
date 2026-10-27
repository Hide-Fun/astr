local({
  job <- readRDS(Sys.getenv("ASTR_JOB_FILE"))
  deadline <- proc.time()[["elapsed"]] + job$run$timeout_seconds
  while (!file.exists(job$start_file)) {
    if (proc.time()[["elapsed"]] >= deadline) {
      quit(save = "no", status = 2L)
    }
    Sys.sleep(0.01)
  }
  .libPaths(unlist(job$library_paths, use.names = FALSE))
  if (job$implementation$type == "source") {
    implementation <- new.env(parent = baseenv())
    for (path in sort(
      list.files(
        file.path(job$implementation$root, "R"),
        pattern = "\\.R$",
        full.names = TRUE
      ),
      method = "radix"
    )) {
      sys.source(path, envir = implementation)
    }
  } else {
    implementation <- loadNamespace(
      "astr",
      lib.loc = dirname(job$implementation$root)
    )
  }
  status <- get("run_worker", implementation)(job)
  quit(save = "no", status = status)
})
