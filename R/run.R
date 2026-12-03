copy_execution_workspace <- function(root, workspace, exclude) {
  links <- list()
  copy_directory <- function(from, to, prefix = "") {
    if (
      !dir.create(to, recursive = TRUE, showWarnings = FALSE) && !dir.exists(to)
    ) {
      stop("Could not create workspace directory: ", to, call. = FALSE)
    }
    if (file.access(from, 4L) != 0L) {
      stop("Source directory is unreadable: ", from, call. = FALSE)
    }
    for (name in sort(
      enc2utf8(list.files(from, all.files = TRUE, no.. = TRUE)),
      method = "radix"
    )) {
      relative <- if (nzchar(prefix)) paste0(prefix, "/", name) else name
      if (!is.null(excluded_by(relative, exclude))) {
        next
      }
      source <- file.path(from, name)
      destination <- file.path(to, name)
      target <- Sys.readlink(source)
      if (!is.na(target) && nzchar(target)) {
        absolute <- if (grepl("^/", target)) {
          target
        } else {
          file.path(dirname(source), target)
        }
        identity <- inspect_graph_path(absolute, root)
        if (identity$identity == "unresolved") {
          stop("Cannot map symbolic link: ", relative, call. = FALSE)
        }
        mapped <- if (identity$scope == "inside_root") {
          if (identical(identity$match_path, root)) {
            workspace
          } else {
            file.path(
              workspace,
              substring(identity$match_path, nchar(root) + 2L)
            )
          }
        } else {
          identity$match_path
        }
        if (!file.symlink(mapped, destination)) {
          stop("Could not copy symbolic link: ", relative, call. = FALSE)
        }
        links[[length(links) + 1L]] <<- list(
          path = relative,
          original_target = target,
          workspace_target = mapped
        )
      } else if (dir.exists(source)) {
        copy_directory(source, destination, relative)
      } else {
        before <- file.info(source)[c("size", "mtime")]
        if (
          !file.copy(source, destination, copy.mode = TRUE, copy.date = TRUE)
        ) {
          stop("Could not copy: ", relative, call. = FALSE)
        }
        after <- file.info(source)[c("size", "mtime")]
        if (!identical(before, after)) {
          stop("File changed while copying: ", relative, call. = FALSE)
        }
      }
    }
    Sys.chmod(to, mode = as.character(file.info(from)$mode))
    invisible(NULL)
  }
  copy_directory(root, workspace)
  list(
    inventory = scan_project(workspace, character(), character()),
    links = links
  )
}

runtime_implementation <- function() {
  root <- get0(
    ".astr_package_root",
    envir = environment(runtime_implementation),
    inherits = FALSE
  )
  if (!is.null(root)) {
    return(list(
      type = "source",
      root = normalizePath(root, winslash = "/", mustWork = TRUE)
    ))
  }
  scope <- environment(runtime_implementation)
  root <- if (isNamespace(scope)) {
    getNamespaceInfo(scope, "path")
  } else {
    system.file(package = "astr")
  }
  if (!nzchar(root)) {
    stop(
      "Runtime requires an installed astr package or its exec/astr entry point.",
      call. = FALSE
    )
  }
  list(
    type = if (file.exists(file.path(root, "R", "audit.R"))) {
      "source"
    } else {
      "namespace"
    },
    root = normalizePath(root, winslash = "/", mustWork = TRUE)
  )
}

write_runtime_snapshot <- function(result, output_dir, json_cache = NULL) {
  target <- file.path(output_dir, "audit.json")
  temporary <- paste0(target, ".tmp")
  if (is.null(json_cache)) {
    write_audit(result, temporary)
  } else {
    fragments <- runtime_json_fragments(canonical_runtime_audit(result), json_cache)
    writeLines(c(fragments, "\n"), temporary, sep = "", useBytes = TRUE)
  }
  if (!file.rename(temporary, target)) {
    stop("Could not save the runtime audit.", call. = FALSE)
  }
  invisible(result)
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

runtime_process_groups <- function() {
  result <- processx::run(
    "/bin/ps",
    c("-axo", "pid=,pgid="),
    error_on_status = FALSE,
    timeout = 2
  )
  if (result$status != 0L) {
    stop("Process groups could not be inspected.", call. = FALSE)
  }
  lines <- strsplit(trimws(result$stdout), "\n", fixed = TRUE)[[1L]]
  pairs <- strsplit(trimws(lines), "[[:space:]]+")
  if (any(lengths(pairs) != 2L)) {
    stop("Process group listing is incomplete.", call. = FALSE)
  }
  values <- matrix(
    suppressWarnings(as.integer(unlist(pairs))),
    ncol = 2L,
    byrow = TRUE
  )
  if (anyNA(values)) {
    stop("Process group identifiers could not be read.", call. = FALSE)
  }
  values
}

runtime_process_alive <- function(handle) {
  tryCatch(
    ps::ps_is_running(handle) &&
      !ps::ps_status(handle) %in% c("zombie", "dead"),
    error = function(error) {
      if (inherits(error, "no_such_process")) FALSE else stop(error)
    }
  )
}

#' Execute a Saved Plan in a Protected Working Copy
#'
#' @description
#' Explicitly executes planned scripts in separate R processes on macOS, retaining
#' static candidates and adding observations of supported R APIs.
#'
#' @param plan An execution-plan list or the path to its JSON file.
#'
#' @param output_dir A new or empty result directory. A fresh shared workspace, logs, events, control files, and \code{audit.json} are saved here. Existing executions are not reused.
#'
#' @details
#' The source-code checksums are verified before execution. Existing project files,
#' empty directories, permissions, and mapped symbolic links are copied, subject to
#' the recorded exclusions. Direct writes outside the workspace and selected
#' recorder files, and direct network access, are denied with macOS sandbox-exec.
#' This is not a complete hostile-code isolation mechanism. There is no unprotected
#' fallback. R packages and missing inputs are never installed or generated by the auditor.
#'
#' Ordinary target errors and timeouts preserve generated files and continue to the
#' next entry. Process groups, inherited tracking markers, and known descendants
#' are used for cleanup. Observation or process-control failures stop later entries.
#' Background processes stopped at entry exit are reported separately. Changed
#' workspace source files are not silently substituted for the planned code.
#' Explicit \code{quit()} and \code{q()} requests retain the native exit status and
#' \code{runLast} behavior. A recorded request followed by a normal process exit
#' continues with the next entry; rejected requests are recorded as cancelled.
#' Coverage remains partial because active calls and shutdown may be incomplete.
#'
#' Operations record start, supplied-path evaluation, and completion or failure.
#' Path expressions are forced once at the API's normal evaluation point. Source
#' invocations retain distinct IDs, local-environment behavior, and working-directory
#' changes. Unique source references link observations to static IO records;
#' unobserved candidates remain. Runtime argument values are not dumped as call text.
#'
#' Versions describe observed API history. Read-to-version links remain candidates,
#' and failed, incomplete, or overlapping writes retain uncertainty. Native and
#' child-process file operations and complete startup/shutdown behavior are not
#' covered. Graphics calls report device opening, not completed files.
#' Omitted paths and connection objects can remain unresolved. A source-expression
#' launcher and wrapped call stack differ from direct Rscript execution.
#' Entry expressions are evaluated as one block with source references retained.
#' As in direct Rscript execution, top-level \code{on.exit()} handlers are not run;
#' handlers inside target functions still run when those functions exit.
#' During observation, \code{commandArgs()} and \code{base::commandArgs()} identify
#' the workspace entry script in the pre-\code{--args} \code{--file} argument.
#' Trailing arguments are preserved, including values beginning with \code{--file=}.
#' Nested source calls retain the entry script's arguments. Native process arguments
#' and \code{.Internal(commandArgs())} still identify the observer launcher.
#'
#' @returns
#' An audit result with \code{mode = "runtime"}, per-run statuses, invocations,
#' operations, version candidates, overwrites, logs, and coverage limitations.
#' The result is also saved to \code{audit.json}. Each worker appends events to its
#' own journal under \code{control/}; after it stops, the controller merges that
#' journal into \code{events.jsonl} and removes the worker journal.
#' Aggregation consumes each worker's records once and retains file versions and
#' dependencies across workers. Status-only snapshots reuse the observed result.
#' JSON snapshots also reuse encoded fields and unchanged chunks of record arrays.
#' Changed or appended chunks are encoded again, including edits to earlier records.
#' Encoded fragments are retained in memory for the run and written directly without
#' assembling a new document-wide string.
#' Every snapshot still writes the complete JSON document through a temporary file.
#' A controlled timeout can preserve an unfinished final event separately before
#' the next worker starts.
#'
#' @seealso
#' \code{plan_audit()}, \code{write_plan()}, \code{astr_cli()}
#'
#' @export
#' @param hash_outputs Whether to compute MD5 hashes when observed file writes return.
run_audit <- function(plan, output_dir, hash_outputs = FALSE) {
  if (!is.logical(hash_outputs) || length(hash_outputs) != 1L || is.na(hash_outputs)) {
    stop("hash_outputs must be TRUE or FALSE.", call. = FALSE)
  }
  if (is.character(plan) && length(plan) == 1L && !is.na(plan)) {
    plan <- jsonlite::fromJSON(plan, simplifyVector = FALSE)
  }
  validate_execution_plan(plan)
  if (
    !identical(unname(Sys.info()[["sysname"]]), "Darwin") ||
      !file.exists("/usr/bin/sandbox-exec")
  ) {
    stop(
      "Runtime observation currently requires macOS sandbox-exec; static scanning and planning remain available.",
      call. = FALSE
    )
  }
  root <- plan$audit$root
  if (
    !is.character(root) ||
      length(root) != 1L ||
      !dir.exists(root) ||
      !identical(root, normalizePath(root, winslash = "/", mustWork = TRUE))
  ) {
    stop("The plan source root is unavailable or changed.", call. = FALSE)
  }
  rscript <- plan$execution$rscript
  if (
    !is.character(rscript) ||
      length(rscript) != 1L ||
      is.na(rscript) ||
      file.access(rscript, 1L) != 0L
  ) {
    stop("The planned Rscript executable is unavailable.", call. = FALSE)
  }
  for (run in plan$runs) {
    if (run$status == "planned") {
      source <- file.path(root, run$script)
      identity <- inspect_graph_path(source, root)
      if (
        identity$scope != "inside_root" ||
          !isTRUE(identity$state$exists) ||
          is.null(run$source_md5) ||
          !identical(astr_hash(source, files = TRUE), run$source_md5)
      ) {
        stop(
          "Planned source changed or is unavailable; create a new plan: ",
          run$script,
          call. = FALSE
        )
      }
    }
  }
  if (
    !is.character(output_dir) ||
      length(output_dir) != 1L ||
      is.na(output_dir) ||
      !nzchar(output_dir)
  ) {
    stop("output_dir must be one new directory.", call. = FALSE)
  }
  if (
    file.exists(output_dir) &&
      (!dir.exists(output_dir) ||
        length(list.files(output_dir, all.files = TRUE, no.. = TRUE)))
  ) {
    stop(
      "output_dir must be new or empty; previous executions are never reused.",
      call. = FALSE
    )
  }
  if (!dir.exists(output_dir) && !dir.create(output_dir, recursive = TRUE)) {
    stop("Could not create output_dir.", call. = FALSE)
  }
  output_dir <- normalizePath(output_dir, winslash = "/", mustWork = TRUE)
  if (is_within(root, output_dir)) {
    stop("output_dir must not contain the source root.", call. = FALSE)
  }
  workspace <- file.path(output_dir, "workspace")
  control <- file.path(output_dir, "control")
  logs <- file.path(output_dir, "logs")
  temporary <- file.path(output_dir, "tmp")
  for (path in c(control, logs, temporary)) {
    dir.create(path)
  }
  events_file <- file.path(output_dir, "events.jsonl")
  file.create(events_file)
  write_plan(plan, file.path(output_dir, "plan.json"))
  exclude <- unlist(plan$audit$configuration$exclude, use.names = FALSE)
  if (is_within(output_dir, root)) {
    exclude <- c(exclude, substring(output_dir, nchar(root) + 2L))
  }
  copy <- copy_execution_workspace(root, workspace, exclude)
  implementation <- runtime_implementation()
  runner <- if (implementation$type == "source") {
    file.path(implementation$root, "inst", "runner", "worker.R")
  } else {
    file.path(implementation$root, "runner", "worker.R")
  }
  if (!file.exists(runner)) {
    stop("The astr worker entry point is missing.", call. = FALSE)
  }
  runs <- lapply(plan$runs, function(run) {
    if (run$status == "planned") {
      run$status <- "pending"
    }
    c(
      run,
      list(
        pid = NULL,
        exit_status = NULL,
        elapsed_seconds = NULL,
        stdout_file = file.path(logs, paste0(run$id, ".stdout.log")),
        stderr_file = file.path(logs, paste0(run$id, ".stderr.log")),
        descendants_terminated = list(),
        cleanup = "not_started"
      )
    )
  })
  issues <- list()
  aggregation <- new_runtime_aggregation(workspace, root, hash_outputs)
  json_cache <- new.env(parent = emptyenv())
  active_process <- NULL
  active_group <- NULL
  on.exit(
    {
      if (!is.null(active_process)) {
        try(active_process$kill_tree(), silent = TRUE)
        try(active_process$kill(), silent = TRUE)
      }
      if (!is.null(active_group)) {
        try(tools::pskill(-active_group, signal = 9L), silent = TRUE)
      }
    },
    add = TRUE
  )
  save_result <- function() {
    result <- integrate_runtime(
      plan,
      runs,
      events_file,
      workspace,
      output_dir,
      copy$inventory,
      issues,
      aggregation
    )
    result$runtime$copied_symlinks <- copy$links
    result$runtime$copy_exclusions <- as.list(exclude)
    write_runtime_snapshot(result, output_dir, json_cache)
    result
  }
  save_result()
  aborted <- FALSE
  for (i in seq_along(runs)) {
    run <- runs[[i]]
    if (run$status != "pending") {
      next
    }
    if (aborted) {
      runs[[i]]$status <- "not_run"
      runs[[i]]$reason <- "observation_or_process_control_failed"
      next
    }
    if (
      !identical(
        astr_hash(file.path(workspace, run$script), files = TRUE),
        run$source_md5
      )
    ) {
      runs[[i]]$status <- "source_changed"
      runs[[i]]$reason <- "workspace_source_changed_since_plan"
      save_result()
      next
    }
    wd <- file.path(workspace, run$working_directory)
    if (
      !dir.exists(wd) ||
        !is_within(
          normalizePath(wd, winslash = "/", mustWork = TRUE),
          workspace
        )
    ) {
      runs[[i]]$status <- "launch_failed"
      runs[[i]]$reason <- "working_directory_outside_workspace_or_missing"
      aborted <- TRUE
      next
    }
    run_temporary <- file.path(temporary, run$id)
    dir.create(run_temporary)
    outcome <- file.path(control, paste0(run$id, ".outcome.json"))
    start_file <- file.path(control, paste0(run$id, ".start"))
    manifest <- file.path(control, paste0(run$id, ".rds"))
    profile <- file.path(control, paste0(run$id, ".sb"))
    run_events <- file.path(control, paste0(run$id, ".events.jsonl"))
    job <- list(
      run = run,
      workspace = workspace,
      events_file = run_events,
      outcome_file = outcome,
      start_file = start_file,
      library_paths = plan$execution$library_paths,
      implementation = implementation,
      scripts = plan$audit$scripts,
      io = plan$audit$io,
      hash_outputs = hash_outputs
    )
    saveRDS(job, manifest)
    writeLines(
      runtime_sandbox_profile(
        workspace,
        run_temporary,
        c(run_events, outcome, run$stdout_file, run$stderr_file)
      ),
      profile
    )
    marker <- ps::ps_mark_tree()
    Sys.unsetenv(marker)
    child_env <- Sys.getenv()
    child_env[[marker]] <- "YES"
    child_env[["ASTR_JOB_FILE"]] <- manifest
    child_env[["TMPDIR"]] <- run_temporary
    child_env[["R_TESTS"]] <- ""
    runs[[i]]$status <- "running"
    save_result()
    started <- proc.time()[["elapsed"]]
    process <- tryCatch(
      processx::process$new(
        "/usr/bin/sandbox-exec",
        c(
          "-f",
          profile,
          rscript,
          "--vanilla",
          runner,
          plan_characters(run$args, "script args")
        ),
        wd = wd,
        env = child_env,
        stdin = NULL,
        stdout = run$stdout_file,
        stderr = run$stderr_file,
        cleanup = TRUE,
        cleanup_tree = TRUE
      ),
      error = function(error) error
    )
    if (inherits(process, "error")) {
      runs[[i]]$status <- "launch_failed"
      runs[[i]]$reason <- conditionMessage(process)
      aborted <- TRUE
      save_result()
      next
    }
    runs[[i]]$pid <- process$get_pid()
    active_process <- process
    timed_out <- FALSE
    known_children <- list()
    group <- NULL
    control_error <- NULL
    tryCatch(
      {
        groups <- runtime_process_groups()
        own <- groups[groups[, 1L] == process$get_pid(), 2L]
        if (length(own) == 1L && own == process$get_pid()) {
          group <- process$get_pid()
          active_group <- group
          writeLines("start", start_file)
        } else if (process$is_alive()) {
          stop("Worker process group could not be confirmed.", call. = FALSE)
        }
        while (process$is_alive()) {
          children <- tryCatch(
            ps::ps_children(process$as_ps_handle(), recursive = TRUE),
            error = function(error) {
              if (process$is_alive()) {
                stop(error)
              }
              list()
            }
          )
          for (child in children) {
            known_children[[as.character(ps::ps_pid(child))]] <- child
          }
          if (proc.time()[["elapsed"]] - started >= run$timeout_seconds) {
            timed_out <- TRUE
            break
          }
          process$wait(timeout = 100)
        }
      },
      interrupt = function(error) {
        control_error <<- "controller_interrupted"
      },
      error = function(error) {
        control_error <<- conditionMessage(error)
      }
    )
    cleanup_error <- NULL
    killed <- integer()
    tryCatch(
      {
        descendants <- ps::ps_find_tree(marker)
        descendants <- Filter(
          function(x) ps::ps_pid(x) != process$get_pid(),
          descendants
        )
        if (!is.null(group)) {
          groups <- runtime_process_groups()
          group_pids <- groups[
            groups[, 2L] == group & groups[, 1L] != process$get_pid(),
            1L
          ]
          for (pid in group_pids) {
            handle <- tryCatch(ps::ps_handle(pid), error = function(error) {
              if (inherits(error, "no_such_process")) NULL else stop(error)
            })
            if (!is.null(handle)) known_children[[as.character(pid)]] <- handle
          }
        }
        alive <- Filter(runtime_process_alive, c(descendants, known_children))
        killed <- unique(vapply(alive, ps::ps_pid, 1L))
        process$kill_tree()
        if (process$is_alive()) {
          process$kill()
        }
        if (!is.null(group) && length(group_pids)) {
          tools::pskill(-group, signal = 9L)
        }
        for (handle in alive) {
          if (runtime_process_alive(handle)) {
            tryCatch(ps::ps_kill(handle), error = function(error) {
              if (runtime_process_alive(handle)) stop(error)
            })
          }
        }
        process$wait(timeout = 1000)
        remaining <- ps::ps_find_tree(marker)
        if (!is.null(group)) {
          groups <- runtime_process_groups()
          pids <- groups[groups[, 2L] == group, 1L]
          for (pid in pids) {
            handle <- tryCatch(ps::ps_handle(pid), error = function(error) {
              if (inherits(error, "no_such_process")) NULL else stop(error)
            })
            if (!is.null(handle)) remaining <- c(remaining, list(handle))
          }
        }
        if (
          process$is_alive() ||
            any(vapply(c(remaining, alive), runtime_process_alive, logical(1)))
        ) {
          stop("Tagged processes remain after cleanup.", call. = FALSE)
        }
      },
      error = function(error) {
        cleanup_error <<- conditionMessage(error)
      }
    )
    runs[[i]]$exit_status <- process$get_exit_status()
    runs[[i]]$elapsed_seconds <- proc.time()[["elapsed"]] - started
    runs[[i]]$descendants_terminated <- as.list(killed)
    runs[[i]]$cleanup <- if (is.null(cleanup_error)) {
      "process_group_and_known_descendants_stopped"
    } else {
      "unconfirmed"
    }
    if (is.null(cleanup_error)) {
      active_process <- NULL
      active_group <- NULL
    }
    completed <- if (file.exists(outcome)) {
      tryCatch(
        jsonlite::fromJSON(outcome, simplifyVector = FALSE),
        error = function(e) NULL
      )
    } else {
      NULL
    }
    completed_valid <- is.list(completed) &&
      is.character(completed$status) &&
      length(completed$status) == 1L &&
      completed$status %in% c("succeeded", "failed", "observer_failed") &&
      is.logical(completed$target_code_started) &&
      length(completed$target_code_started) == 1L &&
      !is.na(completed$target_code_started)
    if (timed_out && is.null(control_error) && is.null(cleanup_error)) {
      interrupted <- preserve_interrupted_event_tail(
        run_events,
        run$id,
        output_dir
      )
      if (!is.null(interrupted)) issues[[length(issues) + 1L]] <- interrupted
    }
    recorded <- read_runtime_events(run_events, run$id)
    if (file.exists(run_events)) {
      if (!file.append(events_file, run_events)) {
        stop("Could not save the worker event journal.", call. = FALSE)
      }
      if (is.null(cleanup_error)) unlink(run_events)
    }
    append_runtime_aggregation(aggregation, recorded)
    if (!is.null(control_error) || !is.null(cleanup_error)) {
      runs[[i]]$status <- "observer_failed"
      runs[[i]]$reason <- control_error %or% cleanup_error
      issues[[length(issues) + 1L]] <- list(
        code = "process_control_failed",
        run_id = run$id,
        message = runs[[i]]$reason
      )
      aborted <- TRUE
    } else if (timed_out) {
      runs[[i]]$status <- "timed_out"
      runs[[i]]$reason <- "time_limit_exceeded"
    } else if (!completed_valid) {
      exit_status <- runs[[i]]$exit_status
      if (
        !length(recorded$issues) &&
          runtime_exit_requested(recorded$events, run$id) &&
          length(exit_status) == 1L &&
          is.finite(exit_status) &&
          exit_status >= 0L
      ) {
        runs[[i]]$status <- if (exit_status == 0L) "succeeded" else "failed"
        runs[[i]]$reason <- "target_called_quit"
        if (exit_status == 0L && length(killed)) {
          runs[[i]]$status <- "children_terminated"
          runs[[i]]$reason <- "background_work_stopped_at_entry_exit"
        }
      } else {
        worker_started <- any(vapply(
          recorded$events,
          function(x) x$run_id == run$id && x$type == "run_start",
          logical(1)
        ))
        runs[[i]]$status <- if (worker_started) {
          "observer_failed"
        } else {
          "launch_failed"
        }
        runs[[i]]$reason <- if (worker_started) {
          "worker_completion_not_recorded"
        } else {
          "worker_start_not_recorded"
        }
        aborted <- TRUE
      }
    } else {
      runs[[i]]$status <- completed$status
      runs[[i]]["reason"] <- list(completed$message)
      if (completed$status == "observer_failed") {
        aborted <- TRUE
      }
      if (
        completed$status == "succeeded" && !identical(runs[[i]]$exit_status, 0L)
      ) {
        runs[[i]]$status <- "failed"
        runs[[i]]$reason <- "nonzero_process_exit_after_worker_completion"
      } else if (completed$status == "succeeded" && length(killed)) {
        runs[[i]]$status <- "children_terminated"
        runs[[i]]$reason <- "background_work_stopped_at_entry_exit"
      }
    }
    if (
      completed_valid &&
        completed$status %in% c("succeeded", "failed") &&
        !timed_out
    ) {
      if (!runtime_journal_complete(recorded$events, run$id, completed)) {
        runs[[i]]$status <- "observer_failed"
        runs[[i]]$reason <- "event_journal_incomplete"
        issues[[length(issues) + 1L]] <- list(
          code = "event_journal_incomplete",
          run_id = run$id,
          message = "Worker completion and the saved event journal do not agree."
        )
        aborted <- TRUE
      }
    }
    result <- save_result()
    corrupt <- Filter(
      function(x) !identical(x$code, "event_record_interrupted"),
      result$runtime$issues
    )
    if (length(corrupt)) aborted <- TRUE
  }
  save_result()
}
