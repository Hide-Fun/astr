evaluate_runtime_history <- function(operations, graph, state, report) {
  if (!length(operations) || !length(graph$versions)) return(invisible(NULL))
  index <- function(items) stats::setNames(items, vapply(items, `[[`, "", "id"))
  versions <- index(graph$versions)
  operations <- index(operations)
  reads <- Filter(function(read) {
    identical(operations[[read$operation_id]]$status, "returned")
  }, graph$dependencies)
  uncertain <- function(reason) audit_determination(
    "undetermined", "order_undetermined", reason, "/runtime/dependencies", "runtime_plan"
  )
  absent <- audit_determination("not_holds")
  unique_version <- function(read) {
    candidates <- read$candidate_version_ids
    if (length(candidates) != 1L) return(NULL)
    version <- versions[[candidates[[1L]]]]
    if (!version$status %in% c("api_returned", "present_origin_unknown")) return(NULL)
    if (!is.null(version$operation_id) && !version$kind %in% c("replace", "append")) return(NULL)
    version$id
  }
  groups <- split(reads, vapply(reads, function(read) {
    operation <- operations[[read$operation_id]]
    key_components(operation$run_id, operation$invocation_id, read$file_id)
  }, ""))
  confirmed_reads <- uncertain_reads <- list()
  for (read in graph$dependencies) {
    if (identical(operations[[read$operation_id]]$status, "returned")) next
    for (version_id in read$candidate_version_ids) {
      uncertain_reads[[version_id]] <- c(uncertain_reads[[version_id]], read$operation_id)
    }
  }
  for (group in groups[sort_keys(names(groups))]) {
    version_ids <- lapply(group, unique_version)
    known <- !vapply(version_ids, is.null, logical(1))
    file_id <- group[[1L]]$file_id
    for (version_id in unique(unlist(version_ids[known], use.names = FALSE))) {
      matching <- group[which(vapply(version_ids, identical, logical(1), version_id))]
      ids <- vapply(matching, `[[`, "", "operation_id")
      confirmed_reads[[version_id]] <- c(confirmed_reads[[version_id]], ids)
      if (length(ids) > 1L) {
        report("redundant_read", "info", "One invocation read the same observed file version more than once.",
               ids, list(file_id), list(version_id))
      } else if (all(known)) {
        report("redundant_read", "info", "This version was read once in the observed invocation.",
               ids, list(file_id), list(version_id), absent)
      }
      producer <- versions[[version_id]]$operation_id
      writer <- if (!is.null(producer)) operations[[producer]]
      reader <- operations[[ids[[1L]]]]
      if (!is.null(writer) && identical(writer$run_id, reader$run_id) &&
          identical(writer$invocation_id, reader$invocation_id)) {
        report("write_then_readback", "info", "An invocation read a file version it wrote.",
               c(producer, ids), list(file_id), list(version_id))
      } else if (!is.null(writer)) {
        report("write_then_readback", "info", "A different invocation wrote the version that was read.",
               c(producer, ids), list(file_id), list(version_id), absent)
      }
    }
    if (any(!known)) {
      for (read in group[!known]) {
        for (version_id in read$candidate_version_ids) {
          uncertain_reads[[version_id]] <- c(uncertain_reads[[version_id]], read$operation_id)
        }
        report("write_then_readback", "info", "The read cannot be attributed to a single file version.",
               read$operation_id, list(file_id), read$candidate_version_ids,
               uncertain("read_version_ambiguous"))
      }
      if (length(group) > 1L) {
        report("redundant_read", "info", "Repeated reads were observed but their file versions cannot all be resolved.",
               vapply(group, `[[`, "", "operation_id"), list(file_id),
               as.list(unique(unlist(lapply(group, `[[`, "candidate_version_ids")))),
               uncertain("read_version_ambiguous"))
      }
    }
  }

  source_reads <- Filter(function(read) {
    identical(operations[[read$operation_id]]$resource, "code")
  }, reads)
  sources <- split(source_reads, vapply(source_reads, function(read) {
    key_components(operations[[read$operation_id]]$run_id, read$file_id)
  }, ""))
  unresolved_access <- function(operation) {
    is.null(operation$path$match_path) || !is.null(operation$path$reason) ||
      !is.null(operation$path_reason) || identical(operation$path$identity, "unresolved")
  }
  unresolved_sources <- vapply(Filter(function(operation) {
    identical(operation$resource, "code") && isTRUE(operation$counts_as_access) &&
      (unresolved_access(operation) || !identical(operation$status, "returned"))
  }, operations), `[[`, "", "run_id")
  for (group in sources[sort_keys(names(sources))]) {
    if (length(group) > 1L) {
      report("repeated_source", "info", "The same file was sourced more than once during a run.",
             vapply(group, `[[`, "", "operation_id"), list(group[[1L]]$file_id))
    } else {
      operation <- operations[[group[[1L]]$operation_id]]
      verdict <- if (operation$run_id %in% unresolved_sources ||
                     length(state$event_issues) || length(state$records$issues)) {
        uncertain("source_coverage_uncertain")
      } else absent
      report("repeated_source", "info", "This file was sourced once in the observed run.",
             group[[1L]]$operation_id, list(group[[1L]]$file_id), verdict = verdict)
    }
  }

  subsequent_versions <- Filter(function(version) !is.null(version$previous_version_id), versions)
  successors <- split(subsequent_versions, vapply(subsequent_versions, `[[`, "", "previous_version_id"))
  untracked_reads <- unique(vapply(Filter(function(operation) {
    identical(operation$operation, "read") && isTRUE(operation$counts_as_access) &&
      unresolved_access(operation)
  }, operations), `[[`, "", "run_id"))
  for (version in versions) {
    if (is.null(version$operation_id) || version$status != "api_returned" ||
        !version$kind %in% c("replace", "append")) next
    readers <- confirmed_reads[[version$id]]
    if (length(readers)) {
      report("dead_write", "info", "The written version was read.",
             c(version$operation_id, readers), list(version$file_id), list(version$id), absent)
      next
    }
    writer <- operations[[version$operation_id]]
    following <- successors[[version$id]]
    next_write <- if (length(following) == 1L) following[[1L]]
    replacement <- if (!is.null(next_write)) operations[[next_write$operation_id]]
    reason <- if (!length(following)) {
      "final_version"
    } else if (
      is.null(replacement) || next_write$status != "api_returned" ||
        next_write$kind != "replace" || !identical(writer$run_id, replacement$run_id) ||
        !identical(writer$pid, replacement$pid) || writer$end_sequence >= replacement$start_sequence
    ) {
      "overwrite_interval_ambiguous"
    } else if (length(state$event_issues) || length(state$records$issues) ||
               writer$run_id %in% untracked_reads || length(uncertain_reads[[version$id]])) {
      "read_coverage_uncertain"
    }
    report(
      "dead_write", if (is.null(reason)) "warning" else "info",
      if (is.null(reason)) "No read of the observed version occurred before its replacement."
      else "Whether the observed write was read before replacement is unresolved.",
      c(version$operation_id, next_write$operation_id), list(version$file_id),
      c(list(version$id), if (!is.null(next_write)) list(next_write$id)),
      if (is.null(reason)) audit_determination("holds") else uncertain(reason)
    )
  }
  evaluate_artifact_hashes(versions, operations, state$hash_outputs, report)
  invisible(NULL)
}

evaluate_artifact_hashes <- function(versions, operations, hash_outputs, report) {
  artifacts <- Filter(function(version) {
    if (version$status != "api_returned" || !version$kind %in% c("replace", "append") ||
        !identical(version$state$type, "file")) return(FALSE)
    source <- operations[[version$operation_id]]$source
    !is.null(source$path) && !is.null(source$location)
  }, versions)
  if (length(artifacts) < 2L) return(invisible(NULL))
  site <- function(version) {
    source <- operations[[version$operation_id]]$source
    key_components(source$path, source$location)
  }
  distinct_writers <- function(items) length(unique(vapply(items, site, ""))) > 1L
  emit <- function(items, message, verdict) {
    report(
      "duplicate_artifact", "info", message,
      vapply(items, `[[`, "", "operation_id"),
      as.list(unique(vapply(items, `[[`, "", "file_id"))),
      as.list(vapply(items, `[[`, "", "id")), verdict
    )
  }
  if (!distinct_writers(artifacts)) return(invisible(NULL))
  hashed <- vapply(artifacts, function(version) !is.null(version$output_hash), logical(1))
  groups <- split(artifacts[hashed], vapply(artifacts[hashed], `[[`, "", "output_hash"))
  matches <- FALSE
  for (group in groups[sort_keys(names(groups))]) {
    if (distinct_writers(group)) {
      matches <- TRUE
      emit(group, "Different write sites produced versions with the same content hash.",
           audit_determination("holds"))
    }
  }
  if (any(!hashed)) {
    emit(
      artifacts, "Some observed outputs have no content hash for comparison.",
      audit_determination(
        "undetermined", "hash_not_computed",
        if (isTRUE(hash_outputs)) "output_hash_unavailable" else "output_hash_disabled",
        "/--hash-outputs", "parameter"
      )
    )
  } else if (!matches) {
    emit(artifacts, "No identical content hashes were observed across different write sites.",
         audit_determination("not_holds"))
  }
  invisible(NULL)
}
