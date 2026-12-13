#!/usr/bin/env Rscript

# Run from the checkout root against saved output from a protected run.
args <- commandArgs(trailingOnly = TRUE)
usage <- "Usage: Rscript tools/benchmark-runtime.R RUN_OUTPUT_DIR [REPEATS]"
if (!length(args) || length(args) > 2L) stop(usage, call. = FALSE)
repeats <- if (length(args) == 2L) suppressWarnings(as.integer(args[[2L]])) else 3L
if (is.na(repeats) || repeats < 1L ||
    (length(args) == 2L && as.character(repeats) != args[[2L]])) {
  stop(usage, call. = FALSE)
}

implementation <- new.env(parent = baseenv())
implementation$.astr_package_root <- normalizePath(".")
for (file in sort(list.files("R", "\\.R$", full.names = TRUE), method = "radix")) {
  sys.source(file, envir = implementation)
}

benchmark_runtime <- function(directory, repeats) {
  audit_file <- file.path(directory, "audit.json")
  journal <- file.path(directory, "events.jsonl")
  if (!file.exists(journal)) stop("Missing events.jsonl.", call. = FALSE)
  audit <- implementation$read_visualization_audit(audit_file, "audit")$audit
  if (!identical(audit$mode, "runtime")) stop("A runtime audit is required.", call. = FALSE)
  runs <- vapply(audit$runtime$runs, `[[`, "", "id")
  output <- tempfile("astr-benchmark-", fileext = ".json")
  on.exit(unlink(output), add = TRUE)
  measurements <- replicate(repeats, {
    decode <- system.time(raw <- implementation$read_runtime_events(journal, runs))
    if (!length(raw$events)) stop("No events accepted by the current journal reader.", call. = FALSE)
    aggregate <- system.time({
      state <- implementation$new_runtime_aggregation(audit$runtime$workspace, audit$root)
      implementation$append_runtime_aggregation(state, raw)
    })
    serialize <- system.time(implementation$write_json_document(audit, output))
    render <- system.time(html <- implementation$runtime_visualization_html(list(audit = audit), NULL, NULL))
    stopifnot(length(html) > 0L)
    c(events = length(raw$events), issues = length(raw$issues),
      decode = decode[["elapsed"]], aggregate = aggregate[["elapsed"]],
      write_json = serialize[["elapsed"]], html = render[["elapsed"]])
  })
  list(
    events = unname(measurements["events", 1L]),
    event_issues = unname(measurements["issues", 1L]),
    journal_bytes = file.size(journal),
    audit_bytes = file.size(audit_file),
    r_version = as.character(getRversion()),
    platform = R.version$platform,
    elapsed_seconds = lapply(c("decode", "aggregate", "write_json", "html"), function(stage) {
      list(stage = stage, samples = as.list(unname(measurements[stage, ])),
           median = stats::median(measurements[stage, ]))
    })
  )
}

cat(jsonlite::toJSON(benchmark_runtime(args[[1L]], repeats), auto_unbox = TRUE, pretty = TRUE), "\n")
