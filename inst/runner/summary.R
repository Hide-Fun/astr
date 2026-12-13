# Static worker. The request and the implementation path come from the
# calling astr process. Project scripts are only inputs to the parser.
local({
  input <- file("stdin", "rb")
  job <- unserialize(input)
  close(input)
  .libPaths(job$library_paths)
  if (job$implementation$type == "source") {
    implementation <- new.env(parent = baseenv())
    files <- list.files(file.path(job$implementation$root, "R"), "\\.R$", full.names = TRUE)
    for (path in sort(files, method = "radix")) sys.source(path, envir = implementation)
  } else {
    implementation <- loadNamespace("astr", lib.loc = dirname(job$implementation$root))
  }
  worker <- do.call(implementation$make_summary_worker, job$arguments, quote = TRUE)
  output <- processx::conn_create_fd(1L, close = FALSE)
  implementation$send_summary_data(lapply(job$tasks, worker), function(bytes) {
    processx::conn_write(output, bytes)
  })
})
