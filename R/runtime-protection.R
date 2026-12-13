runtime_protection_backend <- function(protection, platform = Sys.info()[["sysname"]]) {
  executable <- "/usr/bin/sandbox-exec"
  if (!identical(protection, "macos_write_restricted") ||
      !identical(platform, "Darwin") ||
      file.access(executable, 1L) != 0L) {
    stop(
      "Runtime observation requires the protection backend specified in the plan; macOS sandbox-exec is currently supported.",
      call. = FALSE
    )
  }

  list(prepare = function(workspace, temporary, control, run_id, files, command) {
    profile <- file.path(control, paste0(run_id, ".sb"))
    writeLines(runtime_sandbox_profile(workspace, temporary, files), profile)
    list(command = executable, args = c("-f", profile, command))
  })
}

runtime_sandbox_profile <- function(workspace, temporary, files) {
  quote_path <- function(path) {
    encodeString(
      normalizePath(path, winslash = "/", mustWork = FALSE),
      quote = '"'
    )
  }
  allowed <- c(
    paste0("(subpath ", vapply(c(workspace, temporary), quote_path, ""), ")"),
    paste0("(literal ", vapply(c(files, "/dev/null"), quote_path, ""), ")")
  )
  paste(
    "(version 1)",
    "(allow default)",
    "(deny network*)",
    "(deny file-write*)",
    paste0("(allow file-write* ", paste(allowed, collapse = " "), ")"),
    sep = "\n"
  )
}
