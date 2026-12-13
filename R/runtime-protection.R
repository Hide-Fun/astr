runtime_protection_backend <- function(protection, platform = Sys.info()[["sysname"]]) {
  if (identical(protection, "linux_bubblewrap") && identical(platform, "Linux")) {
    return(linux_runtime_protection())
  }
  executable <- "/usr/bin/sandbox-exec"
  if (!identical(protection, "macos_write_restricted") ||
      !identical(platform, "Darwin") ||
      file.access(executable, 1L) != 0L) {
    stop(
      "Runtime observation requires the protection backend specified in the plan; use a plan for this platform.",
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


runtime_plan_protection <- function(platform = Sys.info()[["sysname"]]) {
  if (identical(platform, "Linux")) "linux_bubblewrap" else "macos_write_restricted"
}

linux_runtime_protection <- function() {
  executable <- unname(Sys.which("bwrap"))
  python <- unname(Sys.which("python3"))
  if (!nzchar(executable) || !nzchar(python)) {
    stop("Linux runtime observation requires bubblewrap, Python 3 and libseccomp.", call. = FALSE)
  }
  list(prepare = function(workspace, temporary, control, run_id, files, command) {
    sandbox_script <- file.path(dirname(command[[3L]]), "linux-seccomp.py")
    if (!file.exists(sandbox_script)) {
      stop("Linux runtime seccomp setup is missing.", call. = FALSE)
    }
    if (!all(file.create(files[1:2]))) {
      stop("Could not prepare Linux runtime recorder files.", call. = FALSE)
    }
    bind <- function(path) c("--bind", path, path)
    list(command = executable, args = c(
      "--unshare-user", "--disable-userns", "--unshare-pid", "--unshare-net",
      "--unshare-ipc", "--unshare-uts", "--new-session", "--die-with-parent",
      "--cap-drop", "ALL", "--ro-bind", "/", "/", "--proc", "/proc", "--dev", "/dev",
      unlist(lapply(c(workspace, temporary, files[1:2]), bind), use.names = FALSE),
      "--", python, "-I", "-S", sandbox_script, command
    ))
  })
}
