static_visualization_html <- function(audit, baseline, title) {
  labels <- jsonlite::parse_json(visualization_asset("static-ja.json"), simplifyVector = TRUE)
  escape <- function(value) {
    value <- gsub("&", "&amp;", as.character(value), fixed = TRUE)
    value <- gsub("<", "&lt;", value, fixed = TRUE)
    gsub(">", "&gt;", value, fixed = TRUE)
  }
  table <- function(key, rows, classes = NULL) {
    table_labels <- labels$tables[[key]]
    title <- table_labels[[1L]]
    headers <- table_labels[-1L]
    cells <- function(values, tag) {
      paste0("<", tag, ">", escape(values), "</", tag, ">", collapse = "")
    }
    body <- vapply(seq_along(rows), function(index) {
      style <- if (is.null(classes)) "" else paste0(' class="', classes[[index]], '"')
      paste0("<tr", style, ">", cells(rows[[index]], "td"), "</tr>")
    }, "")
    paste0("<section><h2>", escape(title), "</h2><table><thead><tr>",
           cells(headers, "th"), "</tr></thead><tbody>", paste(body, collapse = "\n"),
           "</tbody></table></section>")
  }
  files <- stats::setNames(audit$graph$files, vapply(audit$graph$files, `[[`, "", "id"))
  operations <- stats::setNames(audit$io, vapply(audit$io, `[[`, "", "id"))
  accesses <- lapply(audit$graph$accesses, function(access) {
    file <- if (!is.null(access$file_id)) files[[access$file_id]]
    operation <- operations[[access$io_id]]
    candidate <- operation$path$candidates[[access$candidate_index]]
    c(access$script, operation$location$line, access$operation,
      file$match_path %or% candidate$value %or% "",
      paste(vapply(operation$destination$candidates %or% list(), `[[`, "", "value"), collapse = ", "),
      access$reason %or% labels$candidate)
  })
  by_access <- stats::setNames(audit$graph$accesses, vapply(audit$graph$accesses, `[[`, "", "id"))
  dependencies <- lapply(audit$graph$dependencies, function(dependency) {
    producers <- vapply(dependency$producers, function(id) by_access[[id]]$script, "")
    c(by_access[[dependency$reader]]$script, files[[dependency$file_id]]$match_path,
      paste(unique(c(dependency$source_script, producers)), collapse = ", "),
      dependency$input_status)
  })
  unresolved <- lapply(audit$graph$unresolved_io_ids, function(id) {
    operation <- operations[[id]]
    c(operation$script, operation$location$line, operation$operation, operation$call,
      operation$path$reason %or% operation$destination$reason %or% labels$unresolved_candidate)
  })
  findings <- lapply(audit$findings, function(finding) {
    c(finding$code, finding$determination, paste(unlist(finding$scripts), collapse = ", "),
      finding$message)
  })
  cycles <- lapply(audit$graph$cycles, function(cycle) {
    c(cycle$id, paste(unlist(cycle$scripts), collapse = labels$separator),
      paste(unlist(cycle$dependency_ids), collapse = ", "))
  })
  evaluations <- lapply(audit$evaluations, function(evaluation) {
    c(evaluation$code, evaluation$determination,
      paste(vapply(evaluation$blocking %or% list(), `[[`, "", "reason"), collapse = ", "),
      evaluation$resolves_with$input %or% "",
      evaluation$resolves_with$pointer %or% "", evaluation$key)
  })
  comparison <- if (!is.null(baseline)) {
    delta <- diff_audits(baseline, audit)
    if (identical(delta$status, "completed")) {
      rows <- unlist(lapply(names(delta$changes), function(kind) {
        lapply(Filter(function(change) change$classification != "unchanged", delta$changes[[kind]]),
               function(change) c(kind, change$classification, change$base_key %or% "",
                                  change$head_key %or% ""))
      }), recursive = FALSE)
      classes <- vapply(rows, `[[`, "", 2L)
      rows <- lapply(rows, function(row) {
        row[[2L]] <- paste(labels$changes[[row[[2L]]]], paste0("(", row[[2L]], ")"))
        row
      })
      table("diff", rows, classes)
    } else {
      table("incompatible", lapply(delta$reasons, function(reason) {
        c(reason$code, reason$field %or% "")
      }))
    }
  }
  heading <- escape(title %or% paste(labels$title, basename(audit$root)))
  c(
    '<!doctype html><html lang="ja"><head><meta charset="utf-8">',
    '<meta name="viewport" content="width=device-width, initial-scale=1">',
    paste0("<title>", heading, "</title>"),
    "<style>body{font:16px system-ui;margin:2rem auto;padding:0 1rem;max-width:90rem;color:#172033}section{overflow:auto;margin:2rem 0}table{border-collapse:collapse;width:100%}th,td{text-align:left;vertical-align:top;padding:.5rem;border-bottom:1px solid #dce2eb;overflow-wrap:anywhere}th{background:#edf2f7}.added{background:#e5f4e9}.removed{background:#fce9e9}.modified{background:#edf2ff}.unmatched{background:#fff1ce}</style>",
    paste0("</head><body><main><h1>", heading, "</h1>"),
    comparison,
    table("scripts", lapply(audit$scripts, function(script) {
      c(script$path, script$status)
    })),
    table("io", accesses),
    table("dependencies", dependencies),
    table("unresolved", unresolved),
    table("cycles", cycles),
    table("findings", findings),
    table("evaluations", evaluations),
    "</main></body></html>"
  )
}
