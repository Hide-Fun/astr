event_line <- function(run, sequence, type, data) {
  jsonlite::toJSON(list(schema_version = "0.4.2", run_id = run,
    event_id = paste(run, sequence, sep = ":"), sequence = sequence, pid = 1L, time = 0,
    type = type, data = data), auto_unbox = TRUE, null = "null")
}
start_data <- function() list(script = "main.R", working_directory = "/project", r_version = "4.6.0",
                              library_paths = list(), launcher = "Rscript_source_expressions")

test_that("resolved and unresolved runtime paths preserve nullable fields in JSON", {
  root <- project()
  path <- tempfile()
  values <- list(astr:::runtime_path("new.rds", root, root),
                 astr:::runtime_path("missing/../new.rds", root, root))
  expect_null(values[[1L]]$reason)
  expect_equal(values[[2L]]$identity, "unresolved")
  for (value in values) {
    writeLines(event_line("run-0001", 1L, "operation_path",
      list(id = "run-0001:operation:1", path = value)), path)
    read <- astr:::read_runtime_events(path, "run-0001")
    expect_length(read$events, 1L)
    expect_length(read$issues, 0L)
    expect_true(all(c("match_path", "state", "reason") %in% names(read$events[[1L]]$data$path)))
  }
})

test_that("event identity, sequence and completion are checked independently", {
  path <- tempfile()
  lines <- c(event_line("run-0001", 1L, "run_start", start_data()),
             event_line("run-0001", 2L, "target_start", list(invocation_id = "run-0001:invocation:1")),
             event_line("run-0001", 3L, "run_end", list(status = "succeeded", message = NULL, target_code_started = TRUE)))
  writeLines(lines, path)
  read <- astr:::read_runtime_events(path, "run-0001")
  expect_length(read$events, 3L)
  expect_length(read$issues, 0L)
  outcome <- list(status = "succeeded", target_code_started = TRUE)
  expect_true(astr:::runtime_journal_complete(read$events, "run-0001", outcome))
  expect_false(astr:::runtime_journal_complete(read$events[1L], "run-0001", outcome))
  expect_false(astr:::runtime_journal_complete(list(), "run-0001", outcome))
  writeLines(c(lines[[1L]], lines[[1L]], event_line("unknown", 1L, "run_start", start_data())), path)
  invalid <- astr:::read_runtime_events(path, "run-0001")
  expect_length(invalid$events, 1L)
  expect_equal(vapply(invalid$issues, `[[`, "", "code"), c("invalid_event", "invalid_event"))
})

test_that("malformed event payloads remain issues instead of breaking aggregation", {
  path <- tempfile()
  writeLines(c(event_line("run-0001", 1L, "operation_start", list(id = "run-0001:operation:1")), "1"), path)
  invalid <- astr:::read_runtime_events(path, "run-0001")
  expect_length(invalid$events, 0L)
  expect_equal(vapply(invalid$issues, `[[`, "", "code"), c("invalid_event_payload", "invalid_event"))
})

test_that("a truncated event is preserved before the next run appends its journal", {
  output <- project()
  dir.create(file.path(output, "logs"))
  path <- file.path(output, "events.jsonl")
  first <- event_line("run-0001", 1L, "run_start", start_data())
  tail <- charToRaw('{"schema_version":"0.4.2","run_id":')
  writeBin(c(charToRaw(paste0(first, "\n")), tail), path)
  before <- astr:::read_runtime_events(path, "run-0001")
  expect_equal(before$issues[[1L]]$code, "truncated_event")
  issue <- astr:::preserve_interrupted_event_tail(path, "run-0001", output)
  expect_equal(issue$code, "event_record_interrupted")
  expect_identical(readBin(issue$artifact_path, "raw", 1000L), tail)
  stream <- file(path, "a")
  writeLines(event_line("run-0002", 1L, "run_start", start_data()), stream)
  close(stream)
  after <- astr:::read_runtime_events(path, c("run-0001", "run-0002"))
  expect_length(after$events, 2L)
  expect_length(after$issues, 0L)
})

test_that("overlapping API writes retain uncertainty instead of a false overwrite order", {
  state <- list(exists = TRUE, type = "file", size = 1, modified = 0)
  path <- list(match_path = "/workspace/shared.rds", scope = "workspace", identity = "existing_realpath", state = state, reason = NULL)
  operation <- function(id, kind) list(id = id, counts_as_access = TRUE, operation = kind, path = path,
    path_reason = NULL, status = "returned", effect = "replace", after = state)
  operations <- list(a = operation("a", "write"), b = operation("b", "write"), c = operation("c", "read"))
  event <- function(id, type) list(type = type, data = list(id = id))
  events <- list(event("a", "operation_path"), event("b", "operation_path"),
    event("b", "operation_end"), event("a", "operation_end"), event("c", "operation_path"), event("c", "operation_end"))
  graph <- astr:::runtime_dependencies(events, operations, "/workspace", "/source")
  expect_length(graph$overwrites, 0L)
  expect_equal(vapply(graph$versions[-1L], `[[`, "", "status"), rep("overlapping_writes_uncertain", 2L))
  expect_length(graph$dependencies[[1L]]$candidate_version_ids, 2L)
})
