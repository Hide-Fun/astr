event_line <- function(run, sequence, type, data) {
  jsonlite::toJSON(
    list(
      schema_version = "0.4.2",
      run_id = run,
      event_id = paste(run, sequence, sep = ":"),
      sequence = sequence,
      pid = 1L,
      time = 0,
      type = type,
      data = data
    ),
    auto_unbox = TRUE,
    null = "null"
  )
}
start_data <- function() {
  list(
    script = "main.R",
    working_directory = "/project",
    r_version = "4.6.0",
    library_paths = list(),
    launcher = "Rscript_source_expressions"
  )
}

test_that("resolved and unresolved runtime paths preserve nullable fields in JSON", {
  root <- project()
  path <- tempfile()
  values <- list(
    astr:::runtime_path("new.rds", root, root),
    astr:::runtime_path("missing/../new.rds", root, root)
  )
  expect_null(values[[1L]]$reason)
  expect_equal(values[[2L]]$identity, "unresolved")
  for (value in values) {
    writeLines(
      event_line(
        "run-0001",
        1L,
        "operation_path",
        list(id = "run-0001:operation:1", path = value)
      ),
      path
    )
    read <- astr:::read_runtime_events(path, "run-0001")
    expect_length(read$events, 1L)
    expect_length(read$issues, 0L)
    expect_true(all(
      c("match_path", "state", "reason") %in% names(read$events[[1L]]$data$path)
    ))
  }
})

test_that("event identity, sequence and completion are checked independently", {
  path <- tempfile()
  lines <- c(
    event_line("run-0001", 1L, "run_start", start_data()),
    event_line(
      "run-0001",
      2L,
      "target_start",
      list(invocation_id = "run-0001:invocation:1")
    ),
    event_line(
      "run-0001",
      3L,
      "run_end",
      list(status = "succeeded", message = NULL, target_code_started = TRUE)
    )
  )
  writeLines(lines, path)
  read <- astr:::read_runtime_events(path, "run-0001")
  expect_length(read$events, 3L)
  expect_length(read$issues, 0L)
  outcome <- list(status = "succeeded", target_code_started = TRUE)
  expect_true(astr:::runtime_journal_complete(read$events, "run-0001", outcome))
  expect_false(astr:::runtime_journal_complete(
    read$events[1L],
    "run-0001",
    outcome
  ))
  expect_false(astr:::runtime_journal_complete(list(), "run-0001", outcome))
  writeLines(
    c(
      lines[[1L]],
      lines[[1L]],
      event_line("unknown", 1L, "run_start", start_data())
    ),
    path
  )
  invalid <- astr:::read_runtime_events(path, "run-0001")
  expect_length(invalid$events, 1L)
  expect_equal(
    vapply(invalid$issues, `[[`, "", "code"),
    c("invalid_event", "invalid_event")
  )
})

test_that("malformed event payloads remain issues instead of breaking aggregation", {
  path <- tempfile()
  writeLines(
    c(
      event_line(
        "run-0001",
        1L,
        "operation_start",
        list(id = "run-0001:operation:1")
      ),
      "1"
    ),
    path
  )
  invalid <- astr:::read_runtime_events(path, "run-0001")
  expect_length(invalid$events, 0L)
  expect_equal(
    vapply(invalid$issues, `[[`, "", "code"),
    c("invalid_event_payload", "invalid_event")
  )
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
  path <- list(
    match_path = "/workspace/shared.rds",
    scope = "workspace",
    identity = "existing_realpath",
    state = state,
    reason = NULL
  )
  operation <- function(id, kind) {
    list(
      id = id,
      counts_as_access = TRUE,
      operation = kind,
      path = path,
      path_reason = NULL,
      status = "returned",
      effect = "replace",
      after = state
    )
  }
  operations <- list(
    a = operation("a", "write"),
    b = operation("b", "write"),
    c = operation("c", "read")
  )
  event <- function(id, type) list(type = type, data = list(id = id))
  events <- list(
    event("a", "operation_path"),
    event("b", "operation_path"),
    event("b", "operation_end"),
    event("a", "operation_end"),
    event("c", "operation_path"),
    event("c", "operation_end")
  )
  graph <- astr:::runtime_dependencies(
    events,
    operations,
    "/workspace",
    "/source"
  )
  expect_length(graph$overwrites, 0L)
  expect_equal(
    vapply(graph$versions[-1L], `[[`, "", "status"),
    rep("overlapping_writes_uncertain", 2L)
  )
  expect_length(graph$dependencies[[1L]]$candidate_version_ids, 2L)
})

test_that("incremental aggregation retains earlier failures and incomplete writes across runs", {
  file_state <- list(exists = TRUE, type = "file", size = 1, modified = 0)
  path <- list(
    match_path = "/workspace/shared.rds",
    scope = "workspace",
    identity = "existing_realpath",
    state = file_state,
    reason = NULL,
    relative = TRUE
  )
  batch <- function(run, kinds, statuses) {
    events <- list()
    emit <- function(type, data) {
      sequence <- length(events) + 1L
      events[[sequence]] <<- list(
        run_id = run,
        event_id = paste(run, sequence, sep = ":"),
        sequence = sequence,
        pid = 1L,
        type = type,
        data = data
      )
    }
    emit("target_start", list(invocation_id = paste0(run, ":invocation:1")))
    for (i in seq_along(kinds)) {
      id <- paste0(run, ":operation:", i)
      emit(
        "operation_start",
        list(
          id = id,
          invocation_id = paste0(run, ":invocation:1"),
          internal_to = NULL,
          rule = "base::saveRDS",
          operation = kinds[[i]],
          resource = "data",
          counts_as_access = TRUE,
          source = list(
            path = "main.R",
            location = list(line = i),
            match = "unique",
            static_io_ids = list(paste0("io:", i))
          )
        )
      )
      emit("operation_path", list(id = id, path = path))
      if (statuses[[i]] != "incomplete") {
        emit(
          "operation_end",
          list(
            id = id,
            status = statuses[[i]],
            message = NULL,
            effect = "replace",
            path_reason = NULL,
            after = file_state
          )
        )
      }
    }
    list(events = events, issues = list(), line_count = length(events))
  }
  first <- batch("run-0001", c("write", "write"), c("failed", "incomplete"))
  second <- batch("run-0002", c("read", "write", "read"), rep("returned", 3L))
  state <- astr:::new_runtime_aggregation("/workspace", "/source")
  astr:::append_runtime_aggregation(state, first)
  before <- state$graph
  astr:::append_runtime_aggregation(state, second)
  events <- c(first$events, second$events)
  records <- astr:::runtime_records(events)
  expected <- astr:::runtime_dependencies(
    events,
    records$operations,
    "/workspace",
    "/source"
  )
  expect_equal(state$records, records)
  expect_equal(state$graph, expected)
  expect_equal(state$records$started_run_ids, list("run-0001", "run-0002"))
  expect_equal(
    state$graph$versions[[2L]]$status,
    "failed_write_state_uncertain"
  )
  expect_equal(
    state$graph$versions[[3L]]$status,
    "incomplete_write_state_uncertain"
  )
  expect_equal(
    state$graph$versions[[4L]]$status,
    "overlapping_writes_uncertain"
  )
  expect_equal(
    state$graph$dependencies[[1L]]$candidate_version_ids,
    list("version:2", "version:3")
  )
  expect_equal(
    state$graph$dependencies[[2L]]$candidate_version_ids,
    list("version:4", "version:3")
  )
  expect_length(before$versions[[3L]]$overlapping_operation_ids, 0L)
  invalid <- list(
    events = list(),
    issues = list(list(code = "invalid_event", line = 1L)),
    line_count = 1L
  )
  astr:::append_runtime_aggregation(state, invalid)
  expect_equal(
    state$event_issues[[1L]]$line,
    first$line_count + second$line_count + 1L
  )
})

test_that("uncertain write versions cannot establish a repeated read of one version", {
  op <- function(id, sequence, status = "returned") {
    list(id = id, status = status, run_id = "run-1", invocation_id = "entry", pid = 1L,
         start_sequence = sequence, end_sequence = sequence + 1L)
  }
  version <- function(id, write, status, previous = NULL) {
    list(id = id, operation_id = write, file_id = "file-1", status = status,
         kind = "replace", previous_version_id = previous)
  }
  read <- function(id, candidates) {
    list(operation_id = id, file_id = "file-1", candidate_version_ids = as.list(candidates))
  }
  operations <- list(op("write-1", 1L), op("write-2", 3L, "failed"), op("read-1", 5L), op("read-2", 7L))
  graph <- list(
    versions = list(version("version-1", "write-1", "api_returned"),
                    version("version-2", "write-2", "failed_write_state_uncertain", "version-1")),
    dependencies = list(read("read-1", "version-2"), read("read-2", c("version-1", "version-2")))
  )
  findings <- list()
  evaluate_runtime_history(operations, graph, list(), function(
    code, severity, message, operation_ids, file_ids, version_ids, verdict = audit_determination("holds")
  ) {
    findings[[code]] <<- verdict
  })
  expect_identical(findings$redundant_read$determination, "undetermined")
  expect_identical(findings$dead_write$determination, "undetermined")
  expect_identical(findings$write_then_readback$determination, "undetermined")
})
