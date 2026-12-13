read_runtime_events <- function(file, run_ids) {
  lines <- if (file.exists(file)) {
    readLines(file, warn = FALSE, encoding = "UTF-8")
  } else {
    character()
  }
  ended <- TRUE
  if (file.exists(file) && file.info(file)$size > 0) {
    stream <- base::file(file, "rb")
    seek(stream, where = -1, origin = "end")
    ended <- identical(readBin(stream, "raw", 1L), as.raw(10L))
    close(stream)
  }
  events <- issues <- vector("list", length(lines))
  event_count <- issue_count <- 0L
  sequences <- new.env(parent = emptyenv())
  for (i in seq_along(lines)) {
    event <- tryCatch(
      jsonlite::fromJSON(lines[[i]], simplifyVector = FALSE),
      error = function(e) NULL
    )
    if (is.null(event)) {
      issue_count <- issue_count + 1L
      issues[[issue_count]] <- list(
        code = if (i == length(lines) && !ended) {
          "truncated_event"
        } else {
          "invalid_event"
        },
        line = i,
        message = "Event JSON could not be read."
      )
      next
    }
    valid <- is.list(event) &&
      identical(event$schema_version, .astr_event_schema) &&
      is.character(event$run_id) &&
      length(event$run_id) == 1L &&
      event$run_id %in% run_ids &&
      is.numeric(event$sequence) &&
      length(event$sequence) == 1L &&
      is.finite(event$sequence) &&
      event$sequence == (sequences[[event$run_id]] %or% 0L) + 1L &&
      identical(
        event$event_id,
        paste(event$run_id, event$sequence, sep = ":")
      ) &&
      is.list(event$data) &&
      is.character(event$type) &&
      length(event$type) == 1L &&
      event$type %in%
        c(
          "run_start",
          "run_end",
          "target_start",
          "operation_start",
          "operation_path",
          "operation_end",
          "invocation_start",
          "invocation_path",
          "invocation_end",
          "working_directory_changed",
          "exit_request",
          "exit_cancelled"
        )
    if (!isTRUE(valid)) {
      issue_count <- issue_count + 1L
      issues[[issue_count]] <- list(
        code = "invalid_event",
        line = i,
        message = "Event identity or sequence is inconsistent."
      )
      next
    }
    required <- switch(
      event$type,
      run_start = c(
        "script",
        "working_directory",
        "r_version",
        "library_paths",
        "launcher"
      ),
      run_end = c("status", "message", "target_code_started"),
      target_start = "invocation_id",
      operation_start = c(
        "id",
        "invocation_id",
        "target_invocation_id",
        "internal_to",
        "rule",
        "operation",
        "resource",
        "counts_as_access",
        "source",
        "call"
      ),
      operation_path = c("id", "path"),
      operation_end = c(
        "id",
        "status",
        "message",
        "effect",
        "path_reason",
        "after"
      ),
      invocation_start = c(
        "id",
        "parent_id",
        "parent_operation_id",
        "kind",
        "target"
      ),
      invocation_path = c("id", "path"),
      invocation_end = c("id", "status", "message"),
      working_directory_changed = c("operation_id", "working_directory"),
      exit_request = "id",
      exit_cancelled = c("id", "message")
    )
    payload <- event$data
    valid <- all(required %in% names(payload))
    if (event$type == "operation_end" && "transfer_paths" %in% names(payload)) {
      transfer <- payload$transfer_paths
      valid <- valid && is.list(transfer) && setequal(names(transfer), c("from", "to")) &&
        all(vapply(transfer, function(paths) is.list(paths) && is.null(names(paths)) &&
          all(vapply(paths, is.list, FALSE)), FALSE))
    }
    if (event$type == "operation_end" && "output_hash" %in% names(payload)) {
      valid <- valid && is.character(payload$output_hash) &&
        length(payload$output_hash) == 1L && !is.na(payload$output_hash) &&
        grepl("^[0-9a-f]{32}$", payload$output_hash)
    }
    if ("id" %in% required) {
      valid <- valid &&
        is.character(payload$id) &&
        length(payload$id) == 1L &&
        startsWith(payload$id, paste0(event$run_id, ":"))
    }
    if ("status" %in% required) {
      valid <- valid &&
        is.character(payload$status) &&
        length(payload$status) == 1L &&
        payload$status %in% c("returned", "failed", "succeeded")
    }
    if (event$type == "operation_start") {
      valid <- valid &&
        is.list(payload$source) &&
        is.character(payload$source$match) &&
        length(payload$source$match) == 1L &&
        is.logical(payload$counts_as_access) &&
        length(payload$counts_as_access) == 1L &&
        !is.na(payload$counts_as_access) &&
        is.character(payload$operation) &&
        length(payload$operation) == 1L &&
        payload$operation %in% c("read", "write", "delete", "copy", "move", "working_directory")
    }
    if ("path" %in% required) {
      valid <- valid &&
        is.list(payload$path) &&
        all(
          c(
            "value",
            "cwd",
            "resolved_path",
            "match_path",
            "identity",
            "scope",
            "state",
            "relative",
            "reason"
          ) %in%
            names(payload$path)
        )
    }
    if (!isTRUE(valid)) {
      issue_count <- issue_count + 1L
      issues[[issue_count]] <- list(
        code = "invalid_event_payload",
        line = i,
        message = "Event payload is incomplete or inconsistent."
      )
      next
    }
    sequences[[event$run_id]] <- event$sequence
    event_count <- event_count + 1L
    events[[event_count]] <- event
  }
  list(events = events[seq_len(event_count)], issues = issues[seq_len(issue_count)],
       line_count = length(lines))
}

preserve_interrupted_event_tail <- function(file, run_id, output_dir) {
  size <- file.info(file)$size
  if (is.na(size) || size == 0) {
    return(NULL)
  }
  bytes <- readBin(file, "raw", n = size)
  if (utils::tail(bytes, 1L) == as.raw(10L)) {
    return(NULL)
  }
  newline <- which(bytes == as.raw(10L))
  boundary <- if (length(newline)) utils::tail(newline, 1L) else 0L
  tail <- bytes[seq.int(boundary + 1L, length(bytes))]
  valid <- tryCatch(jsonlite::validate(rawToChar(tail)), error = function(e) {
    FALSE
  })
  if (isTRUE(valid)) {
    stream <- base::file(file, "ab")
    writeBin(as.raw(10L), stream)
    close(stream)
    return(NULL)
  }
  artifact <- file.path(
    output_dir,
    "logs",
    paste0(run_id, ".interrupted-event.bin")
  )
  writeBin(tail, artifact)
  stream <- base::file(file, "r+b")
  seek(stream, where = boundary, origin = "start", rw = "write")
  truncate(stream)
  close(stream)
  list(
    code = "event_record_interrupted",
    run_id = run_id,
    artifact_path = artifact,
    message = "An unfinished final record was preserved separately after a controlled timeout."
  )
}

runtime_journal_complete <- function(events, run_id, outcome) {
  current <- Filter(function(x) x$run_id == run_id, events)
  types <- vapply(current, function(x) x$type, "")
  ends <- Filter(function(x) x$type == "run_end", current)
  sum(types == "run_start") == 1L &&
    length(ends) == 1L &&
    identical(ends[[1L]]$data$status, outcome$status) &&
    identical(
      ends[[1L]]$data$target_code_started,
      outcome$target_code_started
    ) &&
    sum(types == "target_start") == as.integer(outcome$target_code_started)
}

runtime_exit_requested <- function(events, run_id) {
  current <- Filter(function(x) x$run_id == run_id, events)
  types <- vapply(current, function(x) x$type, "")
  if (
    sum(types == "run_start") != 1L ||
      sum(types == "target_start") != 1L ||
      "run_end" %in% types
  ) {
    return(FALSE)
  }
  pending <- character()
  for (event in current) {
    if (event$type == "exit_request") {
      pending <- c(pending, event$data$id)
    }
    if (event$type == "exit_cancelled") {
      pending <- setdiff(pending, event$data$id)
    }
  }
  length(pending) > 0L
}

new_runtime_records <- function() {
  state <- new.env(parent = emptyenv())
  for (name in c("operations", "invocations", "active")) {
    state[[name]] <- new.env(parent = emptyenv())
  }
  state$operation_ids <- state$invocation_ids <- character()
  state$links <- state$issues <- state$started_run_ids <- list()
  state
}

runtime_records <- function(events, state = new_runtime_records()) {
  operations <- state$operations
  invocations <- state$invocations
  active <- state$active
  links <- issues <- list()
  operation_ids <- invocation_ids <- character(length(events))
  operation_count <- invocation_count <- 0L
  started <- character()
  for (event in events) {
    data <- event$data
    key <- data$id
    if (event$type == "target_start") {
      started <- unique(c(started, event$run_id))
    }
    if (event$type == "operation_start") {
      if (is.null(key) || !is.null(operations[[key]])) {
        issues[[length(issues) + 1L]] <- list(
          code = "invalid_operation",
          event_id = event$event_id
        )
        next
      }
      operations[[key]] <- c(
        data,
        list(
          run_id = event$run_id,
          pid = event$pid,
          start_sequence = event$sequence,
          end_sequence = NULL,
          status = "incomplete",
          path = NULL,
          path_reason = NULL,
          effect = "unknown",
          after = NULL,
          message = NULL
        )
      )
      active[[key]] <- TRUE
      operation_count <- operation_count + 1L
      operation_ids[[operation_count]] <- key
    } else if (event$type %in% c("operation_path", "operation_end")) {
      if (is.null(key) || is.null(operations[[key]])) {
        issues[[length(issues) + 1L]] <- list(
          code = "unknown_operation",
          event_id = event$event_id
        )
        next
      }
      operation <- operations[[key]]
      if (event$type == "operation_path") {
        operation$path <- data$path
        if (identical(data$path$reason, "literal_data_not_file")) {
          operation$counts_as_access <- FALSE
        }
      } else {
        operation$status <- data$status
        operation$effect <- data$effect
        operation["message"] <- list(data$message)
        operation["path_reason"] <- list(data$path_reason)
        operation["after"] <- list(data$after)
        if (!is.null(data$transfer_paths)) operation$transfer_paths <- data$transfer_paths
        if (!is.null(data$output_hash)) operation$output_hash <- data$output_hash
        operation$end_sequence <- event$sequence
        if (exists(key, active, inherits = FALSE)) {
          rm(list = key, envir = active)
        }
      }
      operations[[key]] <- operation
    } else if (event$type == "working_directory_changed") {
      for (id in ls(active, all.names = TRUE, sorted = FALSE)) {
        op <- operations[[id]]
        if (
          op$run_id == event$run_id &&
            op$status == "incomplete" &&
            isTRUE(op$path$relative) &&
            op$resource != "code"
        ) {
          operations[[
            id
          ]]$path_reason <- "working_directory_changed_during_operation"
        }
      }
    } else if (event$type == "invocation_start") {
      if (is.null(invocations[[key]])) {
        invocation_count <- invocation_count + 1L
        invocation_ids[[invocation_count]] <- key
      }
      invocations[[key]] <- c(
        data,
        list(
          run_id = event$run_id,
          status = "incomplete",
          path = NULL,
          message = NULL
        )
      )
    } else if (event$type %in% c("invocation_path", "invocation_end")) {
      if (is.null(key) || is.null(invocations[[key]])) {
        issues[[length(issues) + 1L]] <- list(
          code = "unknown_invocation",
          event_id = event$event_id
        )
        next
      }
      if (event$type == "invocation_path") {
        invocations[[key]]$path <- data$path
      } else {
        invocations[[key]]$status <- data$status
        invocations[[key]]["message"] <- list(data$message)
      }
    }
  }
  operation_ids <- operation_ids[seq_len(operation_count)]
  invocation_ids <- invocation_ids[seq_len(invocation_count)]
  for (id in operation_ids) {
    operation <- operations[[id]]
    if (
      is.null(operation$internal_to) &&
        identical(operation$source$match, "unique")
    ) {
      links[[length(links) + 1L]] <- list(
        io_id = operation$source$static_io_ids[[1L]],
        operation_id = operation$id,
        run_id = operation$run_id,
        invocation_id = operation$invocation_id,
        status = operation$status
      )
    }
  }
  state$operation_ids <- c(state$operation_ids, operation_ids)
  state$invocation_ids <- c(state$invocation_ids, invocation_ids)
  state$links <- c(state$links, links)
  state$issues <- c(state$issues, issues)
  state$started_run_ids <- as.list(unique(c(
    unlist(state$started_run_ids, use.names = FALSE),
    started
  )))
  list(
    operations = mget(state$operation_ids, operations, inherits = FALSE),
    invocations = unname(mget(
      state$invocation_ids,
      invocations,
      inherits = FALSE
    )),
    links = state$links,
    issues = state$issues,
    started_run_ids = state$started_run_ids
  )
}

new_runtime_graph <- function() {
  state <- new.env(parent = emptyenv())
  for (name in c(
    "files",
    "versions",
    "reads",
    "overwrites",
    "file_index",
    "latest",
    "pending",
    "active_reads",
    "writes"
  )) {
    state[[name]] <- new.env(parent = emptyenv())
  }
  state$read_ids <- character()
  state
}

runtime_dependencies <- function(
  events,
  operations,
  workspace,
  source_root,
  state = new_runtime_graph()
) {
  files <- state$files
  versions <- state$versions
  reads <- state$reads
  overwrites <- state$overwrites
  file_index <- state$file_index
  latest <- state$latest
  pending <- state$pending
  active_reads <- state$active_reads
  writes <- state$writes
  read_ids <- write_ids <- character(length(events))
  read_count <- write_count <- 0L
  new_version <- function(
    file_id,
    operation_id,
    kind,
    state,
    previous = NULL,
    status = "pending"
  ) {
    id <- paste0("version:", length(versions) + 1L)
    versions[[id]] <- list(
      id = id,
      file_id = file_id,
      operation_id = operation_id,
      kind = kind,
      previous_version_id = previous,
      status = status,
      state = state,
      overlapping_operation_ids = list()
    )
    id
  }
  usable <- function(operation) {
    isTRUE(operation$counts_as_access) &&
      operation$operation %in% c("read", "write", "delete") &&
      !is.null(operation$path$match_path) &&
      is.null(operation$path$reason) &&
      is.null(operation$path_reason) &&
      operation$path$identity != "unresolved"
  }
  for (event in events) {
    if (!event$type %in% c("operation_path", "operation_end")) {
      next
    }
    id <- event$data$id
    operation <- operations[[id]]
    if (is.null(operation) || !usable(operation)) {
      next
    }
    path <- operation$path$match_path
    if (operation$rule %in% c("openxlsx::saveWorkbook", "openxlsx::write.xlsx", "ggplot2::ggsave") &&
        !identical(operation$effect, "replace")) next
    if (operation$operation == "delete" &&
        (!identical(operation$effect, "delete") ||
         !identical(operation$status, "returned") ||
         !identical(operation$after$exists, FALSE))) {
      next
    }
    if (event$type == "operation_path") {
      file_id <- file_index[[path]]
      if (is.null(file_id)) {
        file_id <- paste0("runtime-file:", length(files) + 1L)
        file_index[[path]] <- file_id
        logical_path <- if (is_within(path, workspace)) {
          file.path(source_root, substring(path, nchar(workspace) + 2L))
        } else {
          path
        }
        files[[file_id]] <- list(
          id = file_id,
          observed_path = path,
          logical_path = logical_path,
          scope = operation$path$scope,
          identity = operation$path$identity
        )
        latest[[file_id]] <- new_version(
          file_id,
          NULL,
          "first_observed_state",
          operation$path$state,
          status = if (isTRUE(operation$path$state$exists)) {
            "present_origin_unknown"
          } else {
            "absent_or_unknown"
          }
        )
      }
      if (operation$operation == "read") {
        if (is.null(reads[[id]])) {
          read_count <- read_count + 1L
          read_ids[[read_count]] <- id
        }
        overlap <- unlist(
          versions[[latest[[file_id]]]]$overlapping_operation_ids,
          use.names = FALSE
        )
        reads[[id]] <- list(
          operation_id = id,
          file_id = file_id,
          status = operation$status,
          candidate_version_ids = as.list(unique(c(
            latest[[file_id]],
            unlist(
              mget(
                as.character(overlap),
                writes,
                ifnotfound = list(NULL),
                inherits = FALSE
              ),
              use.names = FALSE
            ),
            pending[[file_id]]
          ))),
          basis = "ordered_R_API_observations_only"
        )
        active_reads[[file_id]] <- c(active_reads[[file_id]], id)
      } else if (operation$operation == "write") {
        version <- new_version(
          file_id,
          id,
          "write_attempt",
          NULL,
          latest[[file_id]]
        )
        for (previous in pending[[file_id]]) {
          versions[[version]]$overlapping_operation_ids <- c(
            versions[[version]]$overlapping_operation_ids,
            list(versions[[previous]]$operation_id)
          )
          versions[[previous]]$overlapping_operation_ids <- c(
            versions[[previous]]$overlapping_operation_ids,
            list(id)
          )
        }
        writes[[id]] <- version
        write_count <- write_count + 1L
        write_ids[[write_count]] <- id
        pending[[file_id]] <- c(pending[[file_id]], version)
        for (read_id in active_reads[[file_id]]) {
          reads[[read_id]]$candidate_version_ids <- as.list(unique(c(
            unlist(reads[[read_id]]$candidate_version_ids),
            version
          )))
        }
      }
    } else if (operation$operation == "delete") {
      file_id <- file_index[[path]]
      if (!is.null(file_id) && !length(pending[[file_id]])) {
        version <- new_version(file_id, id, "delete", operation$after,
                               latest[[file_id]], status = "api_returned")
        latest[[file_id]] <- version
        for (read_id in active_reads[[file_id]]) {
          reads[[read_id]]$candidate_version_ids <- c(
            reads[[read_id]]$candidate_version_ids, list(version)
          )
        }
      }
    } else if (operation$operation == "read") {
      file_id <- file_index[[path]]
      active_reads[[file_id]] <- setdiff(active_reads[[file_id]], id)
    } else if (!is.null(writes[[id]])) {
      version_id <- writes[[id]]
      version <- versions[[version_id]]
      version$kind <- operation$effect
      version$status <- if (length(version$overlapping_operation_ids)) {
        "overlapping_writes_uncertain"
      } else if (operation$status == "returned") {
        "api_returned"
      } else {
        "failed_write_state_uncertain"
      }
      version["state"] <- list(operation$after)
      if (!is.null(operation$output_hash)) version$output_hash <- operation$output_hash
      versions[[version_id]] <- version
      if (
        !length(version$overlapping_operation_ids) &&
          operation$status == "returned" &&
          operation$effect == "replace" &&
          isTRUE(operation$path$state$exists)
      ) {
        previous <- versions[[version$previous_version_id]]
        previous_operation <- if (is.null(previous$operation_id)) {
          NULL
        } else {
          operations[[previous$operation_id]]
        }
        same_site <- !is.null(previous_operation) &&
          !is.null(operation$source$path) &&
          identical(previous_operation$source$path, operation$source$path) &&
          !is.null(operation$source$location) &&
          identical(
            previous_operation$source$location,
            operation$source$location
          )
        relation <- if (is.null(previous_operation)) {
          "preexisting_or_unobserved_origin"
        } else if (!same_site) {
          "different_source_sites"
        } else if (
          identical(previous_operation$invocation_id, operation$invocation_id)
        ) {
          "same_site_repeat"
        } else {
          "same_site_different_invocation"
        }
        overwrites[[as.character(length(overwrites) + 1L)]] <- list(
          file_id = version$file_id,
          operation_id = id,
          previous_operation_id = previous$operation_id,
          previous_version_id = previous$id,
          version_id = version$id,
          relation = relation,
          basis = "replace_API_returned_and_path_existed_before_call"
        )
      }
      latest[[version$file_id]] <- version_id
      pending[[version$file_id]] <- setdiff(
        pending[[version$file_id]],
        version_id
      )
    }
  }
  for (id in write_ids[seq_len(write_count)]) {
    version_id <- writes[[id]]
    if (versions[[version_id]]$status == "pending") {
      versions[[version_id]]$status <- "incomplete_write_state_uncertain"
    }
  }
  state$read_ids <- c(state$read_ids, read_ids[seq_len(read_count)])
  ordered <- function(table, ids) {
    if (length(table)) unname(mget(ids, table, inherits = FALSE)) else list()
  }
  list(
    files = ordered(files, paste0("runtime-file:", seq_len(length(files)))),
    versions = ordered(versions, paste0("version:", seq_len(length(versions)))),
    dependencies = ordered(reads, state$read_ids),
    overwrites = ordered(overwrites, as.character(seq_len(length(overwrites))))
  )
}

new_runtime_aggregation <- function(workspace, source_root, hash_outputs = FALSE) {
  state <- new.env(parent = emptyenv())
  state$workspace <- workspace
  state$source_root <- source_root
  state$hash_outputs <- hash_outputs
  state$record_state <- new_runtime_records()
  state$graph_state <- new_runtime_graph()
  state$records <- runtime_records(list(), state$record_state)
  state$graph <- runtime_dependencies(
    list(),
    state$record_state$operations,
    workspace,
    source_root,
    state$graph_state
  )
  state$event_issues <- list()
  state$line_count <- 0L
  state$derived <- NULL
  state
}

# Append a stopped worker's complete batch once. Later workers cannot change it.
append_runtime_aggregation <- function(state, raw) {
  for (i in seq_along(raw$issues)) {
    raw$issues[[i]]$line <- raw$issues[[i]]$line + state$line_count
  }
  state$event_issues <- c(state$event_issues, raw$issues)
  state$line_count <- state$line_count + raw$line_count
  state$records <- runtime_records(raw$events, state$record_state)
  state$graph <- runtime_dependencies(
    raw$events,
    state$record_state$operations,
    state$workspace,
    state$source_root,
    state$graph_state
  )
  state$derived <- NULL
  invisible(state)
}

runtime_observed_result <- function(plan, state) {
  result <- plan$audit
  if (identical(result$schema_version, .astr_audit_schema)) {
    result$inputs$parameters$hash_outputs <- state$hash_outputs
  }
  records <- state$records
  graph <- state$graph
  links_by_io <- split(
    records$links,
    vapply(records$links, function(x) x$io_id, "")
  )
  for (i in seq_along(result$io)) {
    links <- links_by_io[[result$io[[i]]$id]] %or% list()
    result$io[[i]]$runtime_operation_ids <- lapply(links, function(x) {
      x$operation_id
    })
    if (length(links)) result$io[[i]]$execution <- "observed_call"
  }
  runtime_findings <- list()
  runtime_evaluations <- list()
  add <- function(
    code,
    severity,
    message,
    operation_ids,
    file_ids = list(),
    version_ids = list(),
    verdict = audit_determination("holds")
  ) {
    observed <- mget(
      operation_ids,
      state$record_state$operations,
      inherits = FALSE
    )
    operation_ids <- unname(as.list(operation_ids))
    run_ids <- as.list(unique(vapply(observed, function(x) x$run_id, "")))
    if (identical(result$schema_version, .astr_audit_schema)) {
      key <- finding_key(code, unlist(operation_ids, use.names = FALSE))
      runtime_evaluations[[length(runtime_evaluations) + 1L]] <<- c(list(
        code = code, key = key, run_ids = run_ids,
        operation_ids = operation_ids, version_ids = unname(version_ids)
      ), verdict)
      if (identical(verdict$determination, "not_holds")) return(invisible(NULL))
    }
    finding <- list(
      id = paste0("runtime-finding:", length(runtime_findings) + 1L),
      code = code,
      severity = severity,
      message = message,
      scripts = as.list(unique(unlist(
        lapply(observed, function(x) x$source$path),
        use.names = FALSE
      ))),
      io_ids = as.list(unique(unlist(
        lapply(observed, function(x) {
          if (x$source$match == "unique") x$source$static_io_ids else list()
        }),
        use.names = FALSE
      ))),
      access_ids = list(),
      file_ids = unname(file_ids),
      dependency_ids = list(),
      cycle_ids = list(),
      operation_ids = operation_ids,
      run_ids = run_ids,
      version_ids = unname(version_ids)
    )
    if (identical(result$schema_version, .astr_audit_schema)) {
      finding$key <- key
      finding <- c(finding, verdict)
    }
    runtime_findings[[length(runtime_findings) + 1L]] <<- finding
  }
  for (overwrite in graph$overwrites) {
    add(
      "observed_overwrite",
      "warning",
      "A replacement API returned after targeting an existing path; see the previous version and invocation.",
      c(overwrite$previous_operation_id, overwrite$operation_id),
      list(overwrite$file_id),
      list(overwrite$previous_version_id, overwrite$version_id)
    )
  }
  for (operation in records$operations) {
    if (is.null(operation$internal_to) && operation$status == "failed") {
      add(
        "file_operation_failed",
        "warning",
        operation$message %or% "An observed R API call failed.",
        operation$id
      )
    }
  }
  if (identical(result$schema_version, .astr_audit_schema)) {
    evaluate_runtime_history(records$operations, graph, state, add)
  }
  result$findings <- c(result$findings, runtime_findings)
  if (length(runtime_evaluations)) {
    evaluations <- c(result$evaluations, runtime_evaluations)
    result$evaluations <- evaluations[order(
      enc2utf8(vapply(evaluations, `[[`, "", "key")), method = "radix"
    )]
  }
  result
}

integrate_runtime <- function(
  plan,
  runs,
  event_file,
  workspace,
  output_dir,
  copy_inventory,
  process_issues = list(),
  aggregation = NULL
) {
  if (is.null(aggregation)) {
    aggregation <- new_runtime_aggregation(workspace, plan$audit$root)
    append_runtime_aggregation(
      aggregation,
      read_runtime_events(event_file, vapply(runs, function(x) x$id, ""))
    )
  }
  if (is.null(aggregation$derived)) {
    aggregation$derived <- runtime_observed_result(plan, aggregation)
  }
  result <- aggregation$derived
  records <- aggregation$records
  graph <- aggregation$graph
  issues <- c(process_issues, aggregation$event_issues, records$issues)
  result$mode <- "runtime"
  terminal <- vapply(runs, function(x) x$status, "")
  fatal_issues <- Filter(
    function(x) !identical(x$code, "event_record_interrupted"),
    issues
  )
  partial <- length(fatal_issues) ||
    any(
      terminal %in%
        c("pending", "running", "observer_failed", "not_run", "launch_failed")
    )
  result$status <- if (partial) "partial" else "completed"
  result$coverage$target_code_executed <- length(records$started_run_ids) > 0L
  result$coverage$scope <- "static_and_R_API"
  explicit_exit <- any(vapply(
    runs,
    function(x) identical(x$reason, "target_called_quit"),
    logical(1)
  ))
  result$coverage$runtime <- if (
    partial ||
      length(issues) ||
      explicit_exit ||
      any(!terminal %in% c("succeeded", "excluded"))
  ) {
    "partial"
  } else {
    "completed"
  }
  result$coverage$limitations <- c(
    result$coverage$limitations,
    list(
      "Runtime observes supported R API calls during entry evaluation, not arbitrary native or child-process file operations; complete startup and shutdown coverage is not guaranteed.",
      "Successful API return is recorded separately from attempted, failed and incomplete calls; graphics and sink events only report opening an output destination, not completed output.",
      "Optional package hooks are installed when the target loads a package with supported runtime rules. Reads record the API call, not completion of subsequent lazy materialization. Literal readr data is not treated as a file path.",
      "Supplied path expressions are forced once at the API's normal evaluation point; omitted paths and connection objects may remain unresolved.",
      "The source-expression launcher and wrapped calls preserve tested argument/local-environment behavior, but are not identical to an uninstrumented Rscript invocation.",
      "During observation, the public commandArgs API identifies the workspace entry script and preserves trailing arguments; native process arguments still identify the observer launcher.",
      "Explicit quit/q requests are paired with the process exit status. Active calls may remain incomplete, and shutdown coverage is partial even when the process exits successfully.",
      "Runtime versions describe observed API history. Read-to-version links remain candidates because unobserved writes and alias changes may exist.",
      "macOS limits direct filesystem writes and network access for the worker and inherited children; this is not a general hostile-code isolation claim."
    )
  )
  result$runtime <- c(
    list(
      plan_file = file.path(output_dir, "plan.json"),
      events_file = event_file,
      workspace = workspace,
      source_root = plan$audit$root,
      protection = plan$execution$protection,
      initial_files = copy_inventory$files,
      runs = runs,
      issues = issues,
      invocations = records$invocations,
      operations = unname(records$operations),
      static_links = records$links
    ),
    graph
  )
  result$summary$findings <- length(result$findings)
  result$summary$warning_findings <- sum(vapply(
    result$findings,
    function(x) x$severity == "warning",
    logical(1)
  ))
  result$summary$runtime_runs <- length(runs)
  result$summary$runs_succeeded <- sum(terminal == "succeeded")
  result$summary$runs_failed <- sum(
    terminal %in%
      c(
        "failed",
        "timed_out",
        "source_changed",
        "children_terminated",
        "launch_failed",
        "observer_failed"
      )
  )
  result$summary$runtime_operations <- length(records$operations)
  result$summary$observed_overwrites <- length(graph$overwrites)
  result
}
