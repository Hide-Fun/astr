runtime_path <- function(
  value,
  cwd,
  workspace,
  template = FALSE,
  literal_input = FALSE
) {
  result <- list(
    value = NULL,
    cwd = cwd,
    resolved_path = NULL,
    match_path = NULL,
    identity = "unresolved",
    scope = "unknown",
    state = NULL,
    relative = FALSE,
    reason = "non_character_path"
  )
  if (
    literal_input &&
      (inherits(value, "AsIs") ||
        is.raw(value) ||
        (is.character(value) && any(grepl("[\r\n]", value))))
  ) {
    result$reason <- "literal_data_not_file"
    return(result)
  }
  if (
    !is.character(value) ||
      is.object(value) ||
      length(value) != 1L ||
      is.na(value)
  ) {
    return(result)
  }
  result$value <- value
  if (!nzchar(value)) {
    result$reason <- "standard_stream_or_empty_path"
    return(result)
  }
  if (is.null(cwd)) {
    result$reason <- "working_directory_unavailable"
    return(result)
  }
  expanded <- path.expand(value)
  resolved <- literal_path(
    expanded,
    cwd,
    character(),
    FALSE,
    template = template
  )
  if (is.null(resolved$anchored_path)) {
    result$reason <- resolved$reason
    return(result)
  }
  result$resolved_path <- resolved$anchored_path
  result$relative <- !grepl("^/|^~|^[A-Za-z]:", value)
  info <- inspect_graph_path(resolved$anchored_path, workspace)
  result["match_path"] <- list(info$match_path)
  result$identity <- info$identity
  result$scope <- if (info$scope == "inside_root") {
    "workspace"
  } else if (info$scope == "outside_root") {
    "external"
  } else {
    "unknown"
  }
  result["state"] <- list(info$state)
  result["reason"] <- list(info$reason)
  result
}

runtime_source <- function(site, calls, job, rule, rules) {
  result <- list(
    path = NULL,
    location = NULL,
    md5 = NULL,
    static_io_ids = list(),
    match = "none",
    caller = NULL
  )
  direct <- attr(site, "srcref")
  references <- if (inherits(direct, "srcref")) list(direct) else list()
  if (!length(references)) {
    for (call in rev(calls)) {
      ref <- attr(call, "srcref")
      if (!inherits(ref, "srcref")) {
        next
      }
      identity <- call_identity(call[[1L]])
      compatible <- Filter(
        function(x) {
          identical(x$name, identity$name) &&
            (is.null(identity$package) ||
              identical(x$package, identity$package)) &&
            identical(x$runtime_target, rule)
        },
        rules
      )
      if (length(compatible)) {
        references <- list(ref)
        break
      }
      if (is.null(result$caller)) {
        filename <- utils::getSrcFilename(ref, full.names = TRUE)
        if (length(filename) == 1L && nzchar(filename)) {
          if (!grepl("^/|^[A-Za-z]:", filename)) {
            filename <- file.path(
              attr(ref, "srcfile")$wd %or% getwd(),
              filename
            )
          }
          filename <- suppressWarnings(normalizePath(
            filename,
            winslash = "/",
            mustWork = FALSE
          ))
          value <- as.integer(ref)
          result$caller <- list(
            path = if (is_within(filename, job$workspace)) {
              substring(filename, nchar(job$workspace) + 2L)
            } else {
              filename
            },
            location = list(
              line = value[[1L]],
              column = value[[5L]],
              end_line = value[[3L]],
              end_column = value[[6L]]
            )
          )
        }
      }
    }
  }
  for (ref in references) {
    filename <- tryCatch(
      utils::getSrcFilename(ref, full.names = TRUE),
      error = function(e) ""
    )
    if (length(filename) != 1L || !nzchar(filename)) {
      next
    }
    if (!grepl("^/|^[A-Za-z]:", filename)) {
      filename <- file.path(attr(ref, "srcfile")$wd %or% getwd(), filename)
    }
    filename <- suppressWarnings(normalizePath(
      filename,
      winslash = "/",
      mustWork = FALSE
    ))
    if (!is_within(filename, job$workspace)) {
      next
    }
    result$path <- substring(filename, nchar(job$workspace) + 2L)
    values <- as.integer(ref)
    result$location <- list(
      line = values[[1L]],
      column = values[[5L]],
      end_line = values[[3L]],
      end_column = values[[6L]]
    )
    checksum <- astr_hash(filename, files = TRUE)
    result["md5"] <- list(if (is.na(checksum)) NULL else checksum)
    expected <- Filter(function(x) x$path == result$path, job$scripts)
    if (
      length(expected) != 1L ||
        is.null(result$md5) ||
        !identical(expected[[1L]]$md5, result$md5)
    ) {
      result$match <- "source_changed_or_unlisted"
      return(result)
    }
    candidates <- Filter(
      function(x) {
        compatible <- !is.null(rules[[x$rule]]) &&
          identical(rules[[x$rule]]$runtime_target, rule)
        position <- result$location
        compatible &&
          x$script == result$path &&
          x$location$line >= position$line &&
          x$location$end_line <= position$end_line &&
          (x$location$line != position$line ||
            x$location$column >= position$column) &&
          (x$location$end_line != position$end_line ||
            x$location$end_column <= position$end_column)
      },
      job$io
    )
    result$static_io_ids <- as.list(vapply(candidates, function(x) x$id, ""))
    result$match <- if (length(candidates) == 1L) {
      "unique"
    } else if (length(candidates)) {
      "ambiguous"
    } else {
      "none"
    }
    return(result)
  }
  result
}

new_runtime_observer <- function(job) {
  state <- new.env(parent = emptyenv())
  state$sequence <- state$operation <- state$invocation <- state$cwd_epoch <- state$exit_request <- 0L
  state$fault <- NULL
  state$busy <- FALSE
  state$active <- list()
  state$current_invocation <- NULL
  state$bindings <- list()
  state$hooks <- list()
  write_line <- base::writeLines
  loadNamespace("yyjsonr")
  loadNamespace("tools")
  connection <- file(job$events_file, open = "a", encoding = "UTF-8")
  rules <- io_rules()
  primary <- Filter(
    function(x) identical(paste(x$package, x$name, sep = "::"), x$runtime_target),
    rules
  )
  primary[["base::setwd"]] <- list(
    package = "base",
    name = "setwd",
    argument = "dir",
    operation = "working_directory",
    resource = "environment",
    runtime_effect = "control"
  )
  originals <- wrappers <- list()
  observer_error <- function(message) {
    stop(structure(
      list(message = message, call = NULL),
      class = c("astr_observer_error", "error", "condition")
    ))
  }
  record <- function(type, data = list()) {
    if (!is.null(state$fault)) {
      observer_error(state$fault)
    }
    previous <- state$busy
    state$busy <- TRUE
    on.exit(
      {
        state$busy <- previous
      },
      add = TRUE
    )
    tryCatch(
      {
        state$sequence <- state$sequence + 1L
        event <- list(
          schema_version = .astr_event_schema,
          run_id = job$run$id,
          event_id = paste(job$run$id, state$sequence, sep = ":"),
          sequence = state$sequence,
          pid = Sys.getpid(),
          time = as.numeric(Sys.time()),
          type = type,
          data = data
        )
        text <- json_document_text(event, pretty = FALSE)
        write_line(text, connection, useBytes = TRUE)
        flush(connection)
      },
      error = function(error) {
        state$fault <- paste(
          "Observer could not save an event:",
          conditionMessage(error)
        )
        observer_error(state$fault)
      }
    )
    invisible(NULL)
  }
  begin_invocation <- function(kind, target = NULL, parent_operation = NULL) {
    state$invocation <- state$invocation + 1L
    id <- paste0(job$run$id, ":invocation:", state$invocation)
    record(
      "invocation_start",
      list(
        id = id,
        parent_id = state$current_invocation,
        parent_operation_id = parent_operation,
        kind = kind,
        target = target
      )
    )
    id
  }
  invoke <- function(key, call, caller, caller_function, site, calls) {
    rule <- primary[[key]]
    original <- originals[[key]]
    if (
      state$busy ||
        (rule$runtime_effect == "stream_open" &&
          !rule$argument %in% names(call))
    ) {
      call[[1L]] <- original
      return(eval(call, caller))
    }
    state$operation <- state$operation + 1L
    token <- new.env(parent = emptyenv())
    token$id <- paste0(job$run$id, ":operation:", state$operation)
    token$path <- NULL
    token$path_epoch <- state$cwd_epoch
    token$effect <- if (rule$runtime_effect == "append_argument") {
      if ("append" %in% names(call)) "unknown" else "replace"
    } else {
      rule$runtime_effect
    }
    if (rule$operation == "delete" || rule$runtime_effect %in% c("workbook_write", "plot_save")) {
      token$effect <- "unknown"
    }
    token$rule <- key
    token$workbook_write <- rule$runtime_effect == "workbook_write"
    internal <- NULL
    callers <- names(originals)[vapply(
      originals,
      identical,
      logical(1),
      caller_function
    )]
    # Arrow forwarding APIs use eval.parent(), so the original API may
    # appear to have the same caller. The forwarded promise still carries
    # the enclosing observer's path capture.
    path_expression <- call[[rule$argument]]
    capture <- if (is.call(path_expression)) path_expression[[1L]]
    for (active in rev(state$active)) {
      forwarded <- is.function(capture) && identical(capture, active$capture_path)
      if (active$rule %in% callers || forwarded) {
        internal <- active$id
        break
      }
    }
    source <- runtime_source(site, calls, job, key, rules)
    source_call <- if (source$match == "unique") {
      Filter(function(x) x$id == source$static_io_ids[[1L]], job$io)[[1L]]$call
    } else {
      NULL
    }
    parent_invocation <- state$current_invocation
    child_invocation <- if (rule$resource == "code") {
      begin_invocation(rule$name, parent_operation = token$id)
    } else {
      NULL
    }
    operation_start <- list(
      id = token$id,
      invocation_id = parent_invocation,
      target_invocation_id = child_invocation,
      internal_to = internal,
      rule = key,
      operation = rule$operation,
      resource = rule$resource,
      counts_as_access = is.null(internal) &&
        !rule$runtime_effect %in% c("control", "device_open", "stream_open", "dataset", "search", "transfer"),
      source = source,
      call = source_call
    )
    record("operation_start", operation_start)
    state$active[[length(state$active) + 1L]] <- token
    if (!is.null(child_invocation)) {
      state$current_invocation <- child_invocation
    }
    on.exit(
      {
        state$active <- utils::head(state$active, -1L)
        state$current_invocation <- parent_invocation
      },
      add = TRUE
    )
    # Wrap supplied argument expressions, not their evaluated values. The
    # original API forces each promise at its normal point in its own body.
    workbook <- key == "openxlsx::loadWorkbook"
    if (workbook && "isUnzipped" %in% names(call)) {
      capture_unzipped <- function(value) {
        value <- value
        token$unzipped <- !identical(value, FALSE)
        value
      }
      call[["isUnzipped"]] <- as.call(list(capture_unzipped, call[["isUnzipped"]]))
    }
    fread <- key == "data.table::fread"
    fread_sources <- intersect(c("input", "file", "text", "cmd"), names(call))
    path_arguments <- switch(key,
      "ggplot2::ggsave" = character(),
      "data.table::fread" = if (length(fread_sources) == 1L) intersect(fread_sources, c("input", "file")),
      "openxlsx::loadWorkbook" = c(rule$argument, "xlsxFile"),
      "arrow::write_csv_arrow" = c(rule$argument, "file"),
      rule$argument
    )
    if (key %in% c("base::list.files", "base::dir") &&
        !rule$argument %in% names(call)) {
      call[[rule$argument]] <- "."
    }
    glob_pattern <- function(value) {
      any(vapply(c("*", "?", "[", "\\", "{"), grepl, logical(1), x = value, fixed = TRUE))
    }
    deletion_path <- function(path, types = "file", literal = FALSE) {
      if (is.null(path$reason)) {
        if ((!literal && glob_pattern(path$value)) || !identical(path$scope, "workspace") ||
            !path$state$type %in% types ||
            !identical(path$resolved_path, path$match_path) ||
            !identical(Sys.readlink(path$resolved_path), "")) {
          path$reason <- "deletion_target_unconfirmed"
        }
      }
      path
    }
    tree_files <- function(pending) {
      files <- list()
      seen <- new.env(parent = emptyenv())
      while (length(pending)) {
        parent <- pending[[length(pending)]]
        pending[length(pending)] <- NULL
        if (exists(parent$match_path, envir = seen, inherits = FALSE)) next
        seen[[parent$match_path]] <- TRUE
        children <- originals[["base::list.files"]](
          parent$resolved_path, all.files = TRUE, full.names = TRUE, no.. = TRUE
        )
        for (child in children) {
          path <- deletion_path(runtime_path(child, parent$cwd, job$workspace),
                                c("file", "directory"), literal = TRUE)
          if (!is.null(path$reason)) next
          if (identical(path$state$type, "directory")) {
            pending[[length(pending) + 1L]] <- path
          } else {
            files[[length(files) + 1L]] <- path
          }
        }
      }
      files
    }
    if (rule$operation == "delete") {
      capture_recursive <- function(value) {
        token$recursive <- identical(value, TRUE)
        value
      }
      if ("recursive" %in% names(call)) {
        call[["recursive"]] <- as.call(list(capture_recursive, call[["recursive"]]))
      }
      capture_expand <- function(value) {
        value <- value
        if (!is.null(internal) || !identical(token$path_epoch, state$cwd_epoch) ||
            !length(token$delete_arguments)) return(value)
        paths <- token$delete_arguments
        if (identical(value, TRUE)) {
          patterns <- vapply(paths, glob_pattern, FALSE)
          paths <- c(paths[!patterns], originals[["base::Sys.glob"]](paths[patterns]))
        } else if (!identical(value, FALSE)) {
          return(value)
        }
        candidates <- lapply(unique(paths), function(path) {
          deletion_path(runtime_path(path, getwd(), job$workspace),
                        c("file", "directory"), literal = TRUE)
        })
        candidates <- Filter(function(path) is.null(path$reason), candidates)
        files <- Filter(function(path) identical(path$state$type, "file") &&
          !identical(path$match_path, token$single_deletion_path), candidates)
        pending <- if (isTRUE(token$recursive)) {
          Filter(function(path) identical(path$state$type, "directory"), candidates)
        } else list()
        files <- c(files, tree_files(pending))
        token$delete_paths <- files
        value
      }
      expand <- if ("expand" %in% names(call)) call[["expand"]] else TRUE
      call[["expand"]] <- as.call(list(capture_expand, expand))
    }
    transfer <- rule$runtime_effect == "transfer"
    if (transfer && "to" %in% names(call)) {
      capture_destination <- function(value) {
        value <- value
        if (is.character(value) && !is.object(value)) {
          token$transfer_destinations <- lapply(value, runtime_path,
            cwd = getwd(), workspace = job$workspace)
          token$transfer_arguments_to <- token$transfer_destinations
          if (rule$operation == "copy" && length(value) == 1L &&
              identical(token$transfer_destinations[[1L]]$state$type, "directory")) {
            token$transfer_destinations <- lapply(token$transfer_sources, function(path) {
              if (is.null(path$value)) return(runtime_path(NULL, getwd(), job$workspace))
              runtime_path(file.path(value, basename(path$value)), getwd(), job$workspace)
            })
          }
          sources <- token$transfer_sources
          targets <- token$transfer_destinations
          if (length(sources) && length(targets) && is.null(internal) &&
              identical(token$path_epoch, state$cwd_epoch)) {
            sources <- rep_len(sources, length(targets))
            source_keys <- vapply(sources, function(path) path$match_path %or% "", "")
            target_keys <- vapply(targets, function(path) path$match_path %or% "", "")
            indices <- seq_along(targets)
            token$transfer_trees <- stats::setNames(lapply(indices, function(index) {
              from <- sources[[index]]
              to <- targets[[index]]
              overlaps <- function(path, others) {
                any(path == others | startsWith(path, paste0(others, "/")) |
                    startsWith(others, paste0(path, "/")))
              }
              if (!is.null(from$reason) || !is.null(to$reason) ||
                  !identical(from$state$type, "directory") ||
                  !identical(to$scope, "workspace") ||
                  !identical(to$resolved_path, to$match_path) ||
                  overlaps(from$match_path, target_keys) ||
                  overlaps(to$match_path, c(source_keys, target_keys[-index]))) return(NULL)
              members <- tree_files(list(from))
              lapply(members, function(member) {
                relative <- substring(member$match_path, nchar(from$match_path) + 2L)
                list(from = member, to = runtime_path(file.path(to$resolved_path, relative),
                                                       to$cwd, job$workspace))
              })
            }), as.character(indices))
          }
        }
        value
      }
      call[["to"]] <- as.call(list(capture_destination, call[["to"]]))
    }
    record_member <- function(path, action, effect, after) {
      state$operation <- state$operation + 1L
      member <- operation_start
      member$id <- paste0(job$run$id, ":operation:", state$operation)
      member$internal_to <- token$id
      member$operation <- action
      member$counts_as_access <- TRUE
      record("operation_start", member)
      record("operation_path", list(id = member$id, path = path))
      record("operation_end", list(id = member$id, status = "returned", message = NULL,
        effect = effect, path_reason = NULL, after = after))
    }
    for (argument in intersect(path_arguments, names(call))) {
      capture_path <- function(value, alias = FALSE, file_or_command = FALSE) {
        value <- value
        if (alias && is.null(value)) return(value)
        ambiguous_input <- file_or_command && is.character(value) && !is.object(value) &&
          length(value) == 1L && !is.na(value) &&
          (!nzchar(value) || grepl("[ \r\n]", value))
        token$path <- runtime_path(
          if (ambiguous_input) NULL else value,
          getwd(),
          job$workspace,
          template = isTRUE(rule$template),
          literal_input = isTRUE(rule$literal_input)
        )
        if (ambiguous_input) token$path$reason <- "file_or_command_unresolved"
        if (workbook && isTRUE(token$unzipped)) {
          token$path$reason <- "expanded_workbook_directory"
        }
        if (transfer && is.character(value) && !is.object(value)) {
          token$transfer_sources <- lapply(value, function(item) {
            deletion_path(runtime_path(item, getwd(), job$workspace), c("file", "directory"))
          })
        }
        if (rule$operation == "delete") {
          if (is.character(value) && !is.object(value)) {
            token$delete_arguments <- value[!is.na(value) & nzchar(value)]
          }
          token$path <- deletion_path(token$path)
          if (is.null(token$path$reason)) token$single_deletion_path <- token$path$match_path
          if (length(value) > 1L) token$path$reason <- "multiple_deletion_targets"
        }
        # sink(NULL) closes a diversion; connection sinks (including
        # capture.output's textConnection) do not supply a file path.
        if (
          rule$runtime_effect == "stream_open" &&
            (!is.character(value) ||
              is.object(value) ||
              length(value) != 1L ||
              is.na(value))
        ) {
          token$effect <- "control"
        }
        token$path_epoch <- state$cwd_epoch
        record("operation_path", list(id = token$id, path = token$path))
        if (rule$runtime_effect == "device_open" && is.null(token$path$reason)) {
          for (active in rev(state$active)) {
            if (identical(active$rule, "ggplot2::ggsave") && is.null(active$path)) {
              active$path <- token$path
              active$path_epoch <- token$path_epoch
              record("operation_path", list(id = active$id, path = active$path))
              break
            }
          }
        }
        if (!is.null(child_invocation)) {
          record(
            "invocation_path",
            list(id = child_invocation, path = token$path)
          )
        }
        value
      }
      token$capture_path <- capture_path
      call[[argument]] <- as.call(list(
        capture_path,
        call[[argument]],
        identical(argument, "xlsxFile") && workbook,
        fread && identical(argument, "input")
      ))
    }
    if (rule$runtime_effect == "append_argument" && "append" %in% names(call)) {
      capture_append <- function(value) {
        value <- value
        if (
          is.logical(value) &&
            length(value) == 1L &&
            !is.na(value) &&
            !is.object(value)
        ) {
          token$effect <- if (value) "append" else "replace"
        }
        value
      }
      call[["append"]] <- as.call(list(capture_append, call[["append"]]))
    }
    call[[1L]] <- original
    finish <- function(status, message = NULL, result = NULL) {
      if (
        !is.null(token$path) &&
          isTRUE(token$path$relative) &&
          state$cwd_epoch != token$path_epoch &&
          rule$resource != "code" &&
          !isTRUE(token$verified_workbook_path)
      ) {
        token$path$reason <- "working_directory_changed_during_operation"
      }
      destination <- if (is.null(token$path) || is.null(token$path$resolved_path)) {
        NULL
      } else {
        inspect_graph_path(token$path$resolved_path, job$workspace)
      }
      if (rule$operation == "delete" && identical(status, "returned") &&
          identical(result, 0L) && !is.null(token$path) &&
          is.null(token$path$reason) && is.null(destination$reason) &&
          identical(destination$match_path, token$path$match_path) &&
          identical(destination$state$exists, FALSE)) {
        token$effect <- "delete"
      }
      if (identical(status, "returned") && is.integer(result) &&
          length(result) == 1L && !is.na(result) && !is.null(token$delete_paths) &&
          is.null(internal) && identical(state$cwd_epoch, token$path_epoch)) {
        candidates <- Filter(function(path) is.null(path$reason), token$delete_paths)
        paths <- vapply(candidates, `[[`, "", "match_path")
        for (path in candidates[!duplicated(paths)]) {
          after <- inspect_graph_path(path$resolved_path, job$workspace)
          if (!is.null(after$reason) || !identical(after$match_path, path$match_path) ||
              !identical(after$state$exists, FALSE)) next
          record_member(path, "delete", "delete", after$state)
        }
      }
      if (transfer && identical(status, "returned") && is.logical(result) &&
          length(result) && length(token$transfer_sources) &&
          length(token$transfer_destinations) == length(result) &&
          is.null(internal) && identical(state$cwd_epoch, token$path_epoch)) {
        origins <- rep_len(token$transfer_sources, length(result))
        targets <- token$transfer_destinations
        target_keys <- vapply(targets, function(path) path$match_path %or% "", "")
        origin_keys <- vapply(origins, function(path) path$match_path %or% "", "")
        repeated <- duplicated(target_keys) | duplicated(target_keys, fromLast = TRUE)
        disjoint <- !target_keys %in% origin_keys & !origin_keys %in% target_keys
        for (index in which(result & !repeated & disjoint)) {
          pair <- list(from = origins[[index]], to = targets[[index]])
          tree <- identical(pair$from$state$type, "directory")
          pairs <- if (tree) (token$transfer_trees %or% list())[[as.character(index)]] else list(pair)
          for (pair in pairs) {
            from <- pair$from
            to <- pair$to
            if (!is.null(from$reason) || !is.null(to$reason) ||
                !identical(from$state$type, "file") ||
                identical(from$match_path, to$match_path) ||
                !identical(to$scope, "workspace") ||
                !identical(to$resolved_path, to$match_path)) next
            to_after <- inspect_graph_path(to$resolved_path, job$workspace)
            if (!is.null(to_after$reason) || !identical(to_after$match_path, to$match_path) ||
                !identical(to_after$state$type, "file") ||
                !identical(Sys.readlink(to$resolved_path), "")) next
            if (tree && identical(to$state, to_after$state)) next
            from_after <- inspect_graph_path(from$resolved_path, job$workspace)
            record_member(from, "read", "read", from_after$state)
            record_member(to, "write", "replace", to_after$state)
            if (rule$operation == "move" && is.null(from_after$reason) &&
                identical(from_after$match_path, from$match_path) &&
                identical(from_after$state$exists, FALSE)) {
              record_member(from, "delete", "delete", from_after$state)
            }
          }
        }
      }
      if (key == "base::file.copy" && identical(status, "returned") &&
          identical(result, TRUE) && length(token$transfer_destinations) == 1L &&
          identical(state$cwd_epoch, token$path_epoch)) {
        copied <- token$transfer_destinations[[1L]]
        if (is.null(copied$reason) && !is.null(copied$match_path)) {
          for (active in state$active) {
            if (isTRUE(active$workbook_write) &&
                identical(active$path$match_path, copied$match_path)) {
              active$verified_workbook_path <- TRUE
            }
          }
        }
      }
      if (rule$runtime_effect == "workbook_write" && identical(status, "returned") &&
          !identical(result, FALSE) && !is.null(token$path) &&
          is.null(token$path$reason) && is.null(destination$reason) &&
          identical(destination$match_path, token$path$match_path) &&
          identical(destination$state$type, "file") &&
          (isTRUE(token$verified_workbook_path) || identical(result, TRUE) ||
           !identical(token$path$state, destination$state))) {
        token$effect <- "replace"
      }
      if (rule$runtime_effect == "plot_save" && identical(status, "returned") &&
          !is.null(token$path) && identical(result, token$path$value) &&
          is.null(token$path$reason) && is.null(destination$reason) &&
          identical(destination$match_path, token$path$match_path) &&
          identical(destination$state$type, "file") &&
          !identical(token$path$state, destination$state)) {
        token$effect <- "replace"
      }
      output_hash <- NULL
      if (isTRUE(job$hash_outputs) && identical(status, "returned") &&
          rule$operation == "write" && token$effect %in% c("replace", "append") &&
          is.null(token$path$reason) && !is.null(destination$match_path) &&
          is_within(destination$match_path, job$workspace) &&
          identical(destination$state$type, "file") &&
          utils::file_test("-f", destination$match_path)) {
        checksum <- tryCatch(
          suppressWarnings(astr_hash(destination$match_path, files = TRUE)),
          error = function(error) NA_character_
        )
        if (!is.na(checksum)) output_hash <- checksum
      }
      data <- list(
        id = token$id,
        status = status,
        message = message,
        effect = token$effect,
        path_reason = if (is.null(token$path)) {
          if (fread && identical(fread_sources, "text")) "literal_data_not_file"
          else if (fread && identical(fread_sources, "cmd")) "command_input_not_file"
          else "path_argument_not_forced_or_omitted"
        } else {
          token$path$reason
        },
        after = destination$state
      )
      if (transfer) {
        data$transfer_paths <- list(
          from = token$transfer_sources %or% list(),
          to = token$transfer_arguments_to %or% list()
        )
      }
      if (!is.null(output_hash)) data$output_hash <- output_hash
      record("operation_end", data)
      if (!is.null(child_invocation)) {
        record(
          "invocation_end",
          list(id = child_invocation, status = status, message = message)
        )
      }
    }
    answer <- tryCatch(
      withVisible(eval(call, caller)),
      error = function(error) {
        if (inherits(error, "astr_observer_error")) {
          stop(error)
        }
        finish("failed", conditionMessage(error))
        stop(error)
      }
    )
    if (key == "base::setwd") {
      state$cwd_epoch <- state$cwd_epoch + 1L
      record(
        "working_directory_changed",
        list(operation_id = token$id, working_directory = getwd())
      )
    }
    finish("returned", result = answer$value)
    if (answer$visible) answer$value else invisible(answer$value)
  }
  install <- function(rule, wrapper) {
    locations <- list(asNamespace(rule$package))
    if (rule$package == "base") {
      locations <- c(locations, list(baseenv()))
    }
    attached <- paste0("package:", rule$package)
    if (attached %in% search() && rule$package != "base") {
      locations <- c(locations, list(as.environment(attached)))
    }
    for (location in locations) {
      # Only the worker installs these wrappers. Explicit binding replacement
      # preserves lazy arguments without trace exit hooks changing on.exit().
      locked <- bindingIsLocked(rule$name, location)
      current <- get(rule$name, location, inherits = FALSE)
      if (
        any(vapply(
          state$bindings,
          function(x) {
            identical(x$environment, location) &&
              x$name == rule$name &&
              identical(x$wrapper, wrapper)
          },
          logical(1)
        ))
      ) {
        next
      }
      state$bindings[[length(state$bindings) + 1L]] <- list(
        environment = location,
        name = rule$name,
        original = if (identical(current, wrapper)) {
          originals[[paste(rule$package, rule$name, sep = "::")]]
        } else {
          current
        },
        wrapper = wrapper,
        locked = locked
      )
      if (locked) {
        unlockBinding(rule$name, location)
      }
      assign(rule$name, wrapper, location)
      if (locked) lockBinding(rule$name, location)
    }
  }
  install_package <- function(package) {
    previous <- state$busy
    state$busy <- TRUE
    on.exit(
      {
        state$busy <- previous
      },
      add = TRUE
    )
    tryCatch(
      {
        selected <- names(primary)[vapply(
          primary,
          function(rule) rule$package == package,
          logical(1)
        )]
        for (key in selected) {
          rule <- primary[[key]]
          if (!rule$name %in% getNamespaceExports(package)) {
            next
          }
          original <- getExportedValue(package, rule$name)
          if (
            !is.function(original) ||
              !rule$argument %in% names(formals(original))
          ) {
            next
          }
          if (!identical(original, wrappers[[key]])) {
            originals[[key]] <<- original
            scope <- new.env(parent = environment(original))
            scope$.astr_invoke <- invoke
            scope$.astr_key <- key
            wrapper <- original
            environment(wrapper) <- scope
            body(wrapper) <- quote({
              .astr_call <- match.call(expand.dots = TRUE)
              .astr_caller <- parent.frame()
              .astr_parent <- if (sys.parent() == 0L) {
                NULL
              } else {
                sys.function(sys.parent())
              }
              .astr_site <- sys.call()
              .astr_calls <- sys.calls()
              .astr_invoke(
                .astr_key,
                .astr_call,
                .astr_caller,
                .astr_parent,
                .astr_site,
                .astr_calls
              )
            })
            wrappers[[key]] <<- wrapper
          }
          install(rule, wrappers[[key]])
        }
      },
      error = function(error) {
        state$fault <- paste(
          "Could not install observation hooks for",
          package,
          ":",
          conditionMessage(error)
        )
        observer_error(state$fault)
      }
    )
  }
  for (package in unique(vapply(primary, `[[`, "", "package"))) {
    if (package %in% loadedNamespaces()) {
      install_package(package)
    }
    for (event in c("onLoad", "attach")) {
      callback <- local({
        target <- package
        function(...) install_package(target)
      })
      name <- packageEvent(package, event)
      setHook(name, callback, action = "append")
      state$hooks[[length(state$hooks) + 1L]] <- list(
        name = name,
        callback = callback
      )
    }
  }
  # Rscript starts the observer file, so its native argv names worker.R.
  # Present the entry script through the public R API without changing user
  # arguments after --args, including an argument that itself starts --file=.
  arguments <- base::commandArgs()
  separator <- match("--args", arguments, length(arguments) + 1L)
  entry_argument <- which(startsWith(
    arguments[seq_len(separator - 1L)],
    "--file="
  ))
  if (length(entry_argument) != 1L) {
    observer_error("Worker Rscript entry argument could not be identified.")
  }
  arguments[[entry_argument]] <- paste0(
    "--file=",
    file.path(job$workspace, job$run$script)
  )
  command_args <- function(trailingOnly = FALSE) {
    if (trailingOnly) {
      position <- match("--args", arguments, 0L)
      if (position) arguments[-seq_len(position)] else character()
    } else {
      arguments
    }
  }
  install(list(package = "base", name = "commandArgs"), command_args)
  intact <- function() {
    all(vapply(
      state$bindings,
      function(x) {
        identical(get(x$name, x$environment, inherits = FALSE), x$wrapper)
      },
      logical(1)
    ))
  }
  original_quit <- base::quit
  quit_session <- function(save = "default", status = 0, runLast = TRUE) {
    save <- save
    status <- status
    runLast <- runLast
    if (!intact()) {
      observer_error("R observation hooks were changed before quit().")
    }
    state$exit_request <- state$exit_request + 1L
    id <- paste0(job$run$id, ":exit:", state$exit_request)
    record("exit_request", list(id = id))
    tryCatch(original_quit(save, status, runLast), error = function(error) {
      record("exit_cancelled", list(id = id, message = conditionMessage(error)))
      stop(error)
    })
  }
  install(list(package = "base", name = "quit"), quit_session)
  install(list(package = "base", name = "q"), quit_session)
  close_observer <- function() {
    for (hook in state$hooks) {
      setHook(
        hook$name,
        Filter(
          function(callback) !identical(callback, hook$callback),
          getHook(hook$name)
        ),
        action = "replace"
      )
    }
    for (binding in rev(state$bindings)) {
      if (bindingIsLocked(binding$name, binding$environment)) {
        unlockBinding(binding$name, binding$environment)
      }
      assign(binding$name, binding$original, binding$environment)
      if (binding$locked) lockBinding(binding$name, binding$environment)
    }
    close(connection)
  }
  list(
    record = record,
    begin_invocation = begin_invocation,
    state = state,
    intact = intact,
    close = close_observer
  )
}

evaluate_runtime_entry <- function(expressions) {
  block <- as.call(c(list(as.name("{")), as.list(expressions)))
  attr(block, "srcref") <- c(
    list(attr(expressions, "wholeSrcref")),
    attr(expressions, "srcref")
  )
  attr(block, "srcfile") <- attr(expressions, "srcfile")
  # eval() supplies a function context that native Rscript's top level lacks.
  # Clear only that context's exit handlers, including when evaluation fails.
  call <- as.call(list(
    base::tryCatch,
    block,
    finally = as.call(list(base::on.exit, NULL))
  ))
  eval(call, .GlobalEnv)
}

run_worker <- function(job) {
  options(keep.source = TRUE, keep.source.pkgs = TRUE)
  observer <- NULL
  executed <- FALSE
  status <- "observer_failed"
  message <- NULL
  tryCatch(
    {
      observer <- new_runtime_observer(job)
      observer$record(
        "run_start",
        list(
          script = job$run$script,
          working_directory = getwd(),
          r_version = as.character(getRversion()),
          library_paths = as.list(.libPaths()),
          launcher = "Rscript_source_expressions"
        )
      )
      invocation <- observer$begin_invocation(
        "entry",
        file.path(job$workspace, job$run$script)
      )
      observer$state$current_invocation <- invocation
      target_error <- tryCatch(
        {
          observer$state$busy <- TRUE
          expressions <- tryCatch(
            parse(
              file = file.path(job$workspace, job$run$script),
              keep.source = TRUE,
              encoding = "UTF-8"
            ),
            finally = {
              observer$state$busy <- FALSE
            }
          )
          if (length(expressions)) {
            executed <- TRUE
            observer$record("target_start", list(invocation_id = invocation))
            evaluate_runtime_entry(expressions)
          }
          NULL
        },
        error = function(error) error
      )
      if (
        inherits(target_error, "astr_observer_error") ||
          !is.null(observer$state$fault) ||
          !observer$intact()
      ) {
        stop(
          "R observation could not be completed or its hooks were changed.",
          call. = FALSE
        )
      }
      status <- if (is.null(target_error)) "succeeded" else "failed"
      message <- if (is.null(target_error)) {
        NULL
      } else {
        conditionMessage(target_error)
      }
      observer$record(
        "invocation_end",
        list(id = invocation, status = status, message = message)
      )
      observer$record(
        "run_end",
        list(status = status, message = message, target_code_started = executed)
      )
    },
    error = function(error) {
      status <<- "observer_failed"
      message <<- conditionMessage(error)
    }
  )
  if (!is.null(observer)) {
    try(observer$close(), silent = TRUE)
  }
  write_json_document(
    list(status = status, message = message, target_code_started = executed),
    job$outcome_file
  )
  if (!is.null(message)) {
    cat(message, "\n", file = stderr())
  }
  if (status == "succeeded") {
    0L
  } else if (status == "failed") {
    1L
  } else {
    2L
  }
}
