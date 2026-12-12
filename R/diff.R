comparison_fields <- c(
  "key_version", "rules_hash", "policy_hash", "parameters", "r_version", "os"
)

audit_comparison_inputs <- function(audit) {
  inputs <- if (is.list(audit)) audit$inputs
  if (!is.list(inputs) || !all(comparison_fields %in% names(inputs))) {
    return(NULL)
  }
  result <- inputs[comparison_fields]
  if (is.list(result$parameters) && length(result$parameters)) {
    for (field in intersect(c("include", "exclude", "equivalence_levels"), names(result$parameters))) {
      result$parameters[[field]] <- as.list(result$parameters[[field]])
    }
    excluded <- unlist(result$parameters$exclude, use.names = FALSE)
    if (".astr" %in% excluded) {
      # Older CLI versions recorded output filenames inside the reserved directory.
      result$parameters$exclude <- as.list(excluded[!startsWith(excluded, ".astr/")])
    }
    result$parameters <- result$parameters[sort(names(result$parameters), method = "radix")]
  }
  required <- setdiff(comparison_fields, "policy_hash")
  if (any(vapply(result[required], is.null, logical(1)))) {
    return(NULL)
  }
  result
}

comparison_problems <- function(base, head) {
  if (is.null(base) || is.null(head)) {
    return(list(list(code = "comparison_inputs_missing")))
  }
  different <- Filter(function(field) !identical(base[[field]], head[[field]]), comparison_fields)
  lapply(different, function(field) list(code = "comparison_input_changed", field = field))
}

read_saved_audit <- function(file) {
  yyjsonr::read_json_file(
    file, obj_of_arrs_to_df = FALSE, arr_of_objs_to_df = FALSE,
    arr_of_arrs_to_matrix = FALSE
  )
}

sort_keys <- function(x) sort(unique(enc2utf8(as.character(x))), method = "radix")

audit_diff_entities <- function(audit) {
  index <- function(records, field) {
    stats::setNames(records, vapply(records, `[[`, "", field))
  }
  entity <- function(key, content, group = key, identity_keys = character(), bytes = NULL) {
    list(key = key, group = group, content = content, identity_keys = identity_keys, bytes = bytes)
  }
  scripts <- index(audit$scripts, "path")
  io <- index(audit$io, "id")
  access <- index(audit$graph$accesses, "id")
  files <- index(audit$graph$files, "id")
  script_identity <- function(path) scripts[[path]]$key %or% script_key(path)
  io_identity <- function(ids) sort_keys(vapply(ids, function(id) io[[id]]$key, ""))
  dep_edges <- list()
  edges_by_id <- list()
  for (dep in audit$graph$dependencies) {
    reader <- access[[dep$reader]]
    file <- files[[dep$file_id]]$key
    writer <- vapply(dep$producers, function(id) access[[id]]$script, "")
    origins <- sort_keys(c(writer, dep$source_script))
    if (!length(origins)) {
      origins <- list(NULL)
    }
    for (origin in origins) {
      from <- if (!is.null(origin)) script_identity(origin)
      key <- key_components(from, script_identity(reader$script), file)
      relevant <- unlist(dep$producers[writer %in% origin], use.names = FALSE)
      evidence <- sort_keys(c(
        dep_edges[[key]]$identity_keys,
        io_identity(lapply(c(dep$reader, relevant), function(id) access[[id]]$io_id))
      ))
      previous <- dep_edges[[key]]
      status <- sort_keys(c(previous$content$status, dep$input_status))
      source <- isTRUE(previous$content$source) || isTRUE(dep$source_script %in% origin)
      dep_edges[[key]] <- c(
        entity(key, list(status = status, evidence = evidence, source = source),
          identity_keys = evidence
        ),
        list(from = from, to = script_identity(reader$script))
      )
      edges_by_id[[dep$id]] <- c(edges_by_id[[dep$id]], key)
    }
  }
  cycles <- lapply(audit$graph$cycles, function(cycle) {
    members <- sort_keys(vapply(cycle$scripts, script_identity, ""))
    edges <- sort_keys(unlist(edges_by_id[unlist(cycle$dependency_ids)], use.names = FALSE))
    edges <- Filter(function(key) {
      edge <- dep_edges[[key]]
      isTRUE(edge$from %in% members) && edge$to %in% members
    }, edges)
    evidence <- sort_keys(unlist(lapply(dep_edges[edges], `[[`, "identity_keys"), use.names = FALSE))
    entity(key_components(as.list(members)), lapply(dep_edges[edges], `[[`, "content"),
      identity_keys = evidence
    )
  })
  graph_files <- lapply(files, function(file) {
    entity(file$key, file[c("identity", "scope", "state")], bytes = file$content_hash)
  })
  inventory <- lapply(audit$files, function(file) {
    key <- file.path(audit$root, file$path)
    entity(key, file[c("type", "size", "modified", "link_target")], bytes = file$content_hash)
  })
  graph_files <- index(graph_files, "key")
  inventory <- index(inventory, "key")
  inventory <- inventory[setdiff(names(inventory), names(graph_files))]
  findings <- lapply(audit$findings, function(finding) {
    content <- finding[c("severity", "determination", "blocking")]
    c(entity(finding$key, content, identity_keys = c(
      io_identity(finding$io_ids), unlist(finding$definition_keys, use.names = FALSE)
    )),
      list(determination = finding$determination, severity = finding$severity))
  })
  list(
    script = lapply(scripts, function(x) entity(x$key, x[c("status", "md5")])),
    definition = lapply(audit$definitions, function(x) entity(x$key, x$content_hash, x$identity_group)),
    io = lapply(io, function(x) entity(x$key, x$content_hash, x$identity_group, identity_keys = x$key)),
    file = c(graph_files, inventory),
    dependency = dep_edges,
    cycle = cycles,
    finding = index(findings, "key")[!duplicated(vapply(findings, `[[`, "", "key"))]
  )
}

compare_entities <- function(base, head, uncertain_keys = character()) {
  key <- function(x) vapply(x, `[[`, "", "key", USE.NAMES = FALSE)
  group <- function(x) {
    x <- x[order(enc2utf8(key(x)), method = "radix")]
    split(x, enc2utf8(vapply(x, `[[`, "", "group")))
  }
  left <- group(base)
  right <- group(head)
  records <- list()
  emit <- function(category, before = NULL, after = NULL) {
    transition <- NULL
    if (!is.null(before$determination) || !is.null(after$determination)) {
      transition <- switch(category,
        added = "new", removed = "resolved", unmatched = NULL,
        if (identical(before$determination, after$determination)) {
          "persisting"
        } else {
          "determination_changed"
        }
      )
    }
    records[[length(records) + 1L]] <<- list(
      classification = category, base_key = before$key, head_key = after$key,
      transition = transition, base_determination = before$determination,
      head_determination = after$determination
    )
  }
  compare <- function(before, after) {
    category <- if (any(c(before$identity_keys, after$identity_keys) %in% uncertain_keys)) {
      "unmatched"
    } else if (is.null(before)) {
      "added"
    } else if (is.null(after)) {
      "removed"
    } else if (
      identical(before$content, after$content) &&
        (is.null(before$bytes) || is.null(after$bytes) || identical(before$bytes, after$bytes))
    ) {
      "unchanged"
    } else {
      "modified"
    }
    emit(category, before, after)
  }
  for (name in sort_keys(c(names(left), names(right)))) {
    before <- left[[name]]
    after <- right[[name]]
    if (max(length(before), length(after)) <= 1L) {
      compare(before[[1L]], after[[1L]])
      next
    }
    content <- function(x) vapply(
      x, function(record) key_components(record$content), "", USE.NAMES = FALSE
    )
    a <- content(before)
    b <- content(after)
    if (identical(key(before), key(after)) && identical(a, b)) {
      for (i in seq_along(before)) compare(before[[i]], after[[i]])
      next
    }
    used <- rep(FALSE, length(after))
    for (i in seq_along(before)) {
      matched <- which(b == a[[i]])
      if (sum(a == a[[i]]) == 1L && length(matched) == 1L) {
        compare(before[[i]], after[[matched]])
        used[[matched]] <- TRUE
      } else {
        emit("unmatched", before = before[[i]])
      }
    }
    for (record in after[!used]) emit("unmatched", after = record)
  }
  records
}

unmatched_entity_keys <- function(changes) {
  ambiguous <- Filter(function(x) x$classification == "unmatched", changes)
  unlist(lapply(ambiguous, function(x) c(x$base_key, x$head_key)), use.names = FALSE)
}

#' Compare two saved audit reports
#'
#' @param base,head Paths to saved audit JSON files, or audit lists from
#'   \code{audit_project()}.
#' @returns A list with comparison status, reasons, and changes by entity type.
#' @export
diff_audits <- function(base, head) {
  if (is.character(base)) base <- read_saved_audit(base)
  if (is.character(head)) head <- read_saved_audit(head)
  problems <- comparison_problems(audit_comparison_inputs(base), audit_comparison_inputs(head))
  result <- list(
    schema_version = .astr_audit_schema, type = "audit_diff",
    status = if (length(problems)) "incompatible" else "completed",
    reasons = problems, changes = NULL
  )
  if (length(problems)) return(result)
  before <- audit_diff_entities(base)
  after <- audit_diff_entities(head)
  io_changes <- compare_entities(before$io, after$io)
  definition_changes <- compare_entities(before$definition, after$definition)
  uncertain_keys <- unmatched_entity_keys(c(io_changes, definition_changes))
  result$changes <- stats::setNames(lapply(names(before), function(type) {
    switch(type,
      io = io_changes,
      definition = definition_changes,
      compare_entities(before[[type]], after[[type]], uncertain_keys)
    )
  }), names(before))
  result
}
