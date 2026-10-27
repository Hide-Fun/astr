project <- function(files = list()) {
  root <- tempfile("astr-test-")
  dir.create(root)
  for (name in names(files)) {
    path <- file.path(root, name)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(files[[name]], path, useBytes = TRUE)
  }
  normalizePath(root, winslash = "/")
}

codes <- function(result) vapply(result$diagnostics, `[[`, "", "code")
paths <- function(result) {
  vapply(
    result$io,
    function(x) if (is.null(x$path$literal)) NA_character_ else x$path$literal,
    ""
  )
}
runtime_macos <- function() {
  skip_if(
    Sys.info()[["sysname"]] != "Darwin",
    "Runtime protection currently requires macOS"
  )
}
execute_fixture <- function(root, ...) {
  run_audit(plan_audit(root, ...), tempfile("astr-execution-"))
}
