visualization_fixture <- function() {
  audit <- audit_project(project())
  audit$root <- "/recorded/project"
  audit$mode <- "runtime"
  audit$coverage$runtime <- "partial"
  run <- function(id, script, status, elapsed = NULL) {
    list(
      id = id,
      script = script,
      source_md5 = paste0("hash-", id),
      status = status,
      reason = if (status == "failed") "an expected error" else NULL,
      working_directory = ".",
      args = list(),
      timeout_seconds = 10,
      pid = NULL,
      exit_status = if (status == "succeeded") 0L else NULL,
      elapsed_seconds = elapsed,
      stdout_file = "/unavailable/stdout.log",
      stderr_file = "/unavailable/stderr.log",
      descendants_terminated = list(),
      cleanup = "not_started"
    )
  }
  state <- list(exists = TRUE, type = "file", size = 5, modified = 0)
  path <- function(value, scope = "workspace") {
    list(
      value = value,
      cwd = "/recorded/copy",
      resolved_path = value,
      match_path = value,
      identity = "existing_realpath",
      scope = scope,
      state = state,
      relative = FALSE,
      reason = NULL
    )
  }
  operation <- function(
    id,
    run,
    action,
    target,
    counted = TRUE,
    resource = "data",
    scope = "workspace"
  ) {
    list(
      id = id,
      invocation_id = NULL,
      target_invocation_id = NULL,
      internal_to = NULL,
      rule = if (action == "read") "base::readRDS" else "base::saveRDS",
      operation = action,
      resource = resource,
      counts_as_access = counted,
      source = list(
        path = NULL,
        location = NULL,
        md5 = NULL,
        static_io_ids = list(),
        match = "none",
        caller = list(path = "helper/io.R", location = list(line = 7L))
      ),
      call = NULL,
      run_id = run,
      pid = 1L,
      start_sequence = 1L,
      end_sequence = 2L,
      status = "returned",
      path = path(target, scope),
      path_reason = NULL,
      effect = if (action == "read") "read" else "replace",
      after = state,
      message = NULL
    )
  }
  file <- function(id, name, scope = "workspace") {
    list(
      id = id,
      observed_path = name,
      logical_path = sub(
        "/recorded/copy",
        "/recorded/project",
        name,
        fixed = TRUE
      ),
      scope = scope,
      identity = "existing_realpath"
    )
  }
  version <- function(id, operation = NULL, file = "f1") {
    list(
      id = id,
      file_id = file,
      operation_id = operation,
      kind = if (is.null(operation)) "first_observed_state" else "replace",
      previous_version_id = NULL,
      status = if (is.null(operation)) {
        "present_origin_unknown"
      } else {
        "api_returned"
      },
      state = state,
      overlapping_operation_ids = list()
    )
  }
  dependency <- function(operation, version, file = "f1") {
    list(
      operation_id = operation,
      file_id = file,
      status = "returned",
      candidate_version_ids = list(version),
      basis = "ordered_R_API_observations_only"
    )
  }
  runtime <- list(
    plan_file = "/unavailable/plan.json",
    events_file = "/unavailable/events.jsonl",
    workspace = "/recorded/copy",
    source_root = audit$root,
    protection = "macos_write_restricted",
    initial_files = list(),
    runs = list(
      run("run-a", "pipeline/write.R", "succeeded", 1.125),
      run("run-b", "pipeline/read.R", "failed", 2.875),
      run("run-c", "archive/legacy.R", "excluded"),
      run("run-d", "not_started.R", "not_run")
    ),
    issues = list(),
    invocations = list(),
    static_links = list(),
    operations = list(
      operation("w1", "run-a", "write", "/recorded/copy/results/shared.rds"),
      operation("r1", "run-b", "read", "/recorded/copy/results/shared.rds"),
      operation("w2", "run-b", "write", "/recorded/copy/results/shared.rds"),
      operation("self", "run-a", "read", "/recorded/copy/results/shared.rds"),
      operation(
        "external",
        "run-b",
        "read",
        "/recorded/library/package.rds",
        scope = "external"
      ),
      operation(
        "internal",
        "run-a",
        "write",
        "/recorded/copy/results/shared.rds",
        counted = FALSE
      ),
      operation(
        "plot",
        "run-b",
        "write",
        "/recorded/copy/figure.pdf",
        counted = FALSE,
        resource = "plot"
      )
    ),
    files = list(
      file("f1", "/recorded/copy/results/shared.rds"),
      file("f2", "/recorded/library/package.rds", "external")
    ),
    versions = list(
      version("v0"),
      version("v1", "w1"),
      version("v2", "w2"),
      version("external-v0", file = "f2")
    ),
    dependencies = list(
      dependency("r1", "v1"),
      dependency("self", "v1"),
      dependency("external", "external-v0", "f2")
    ),
    overwrites = list(list(
      file_id = "f1",
      operation_id = "w1",
      previous_operation_id = NULL,
      previous_version_id = "v0",
      version_id = "v1",
      relation = "preexisting_or_unobserved_origin"
    )),
    copied_symlinks = list(),
    copy_exclusions = list()
  )
  runtime$operations[[6L]]$internal_to <- "w1"
  runtime$operations[[7L]]$effect <- "device_open"
  audit$runtime <- runtime
  audit
}

embedded_visualization <- function(file) {
  html <- paste(
    readLines(file, warn = FALSE, encoding = "UTF-8"),
    collapse = "\n"
  )
  start <- '<script id="astr-data" type="application/json">'
  payload <- strsplit(html, start, fixed = TRUE)[[1L]][[2L]]
  payload <- strsplit(payload, "</script>", fixed = TRUE)[[1L]][[1L]]
  jsonlite::fromJSON(payload, simplifyVector = FALSE)
}

test_that("runtime visualization follows the read's recorded version, not the last writer", {
  audit <- visualization_fixture()
  data <- astr:::visualization_data(audit)
  expect_length(data$runs, 4L)
  expect_length(data$dependencies, 1L)
  expect_equal(data$dependencies[[1L]]$from, "run-a")
  expect_equal(data$dependencies[[1L]]$to, "run-b")
  expect_equal(data$dependencies[[1L]]$versionId, "v1")
  expect_equal(data$dependencies[[1L]]$path, "results/shared.rds")
  expect_false(data$dependencies[[1L]]$uncertain)
  expect_equal(data$runs[[1L]]$overwrites, 1L)
  expect_equal(data$runs[[2L]]$readFiles, 1L)
  expect_equal(data$runs[[2L]]$writeFiles, 1L)
  expect_equal(data$runs[[1L]]$seconds, 1.125)
  expect_equal(data$runs[[3L]]$status, "excluded")
  expect_null(data$runs[[3L]]$seconds)
  expect_equal(data$runs[[4L]]$status, "not_run")
  expect_equal(data$operations[[1L]]$source, "helper/io.R")
  expect_equal(data$operations[[1L]]$line, 7L)
  expect_false("internal" %in% vapply(data$operations, `[[`, "", "id"))
  expect_true("plot" %in% vapply(data$operations, `[[`, "", "id"))
  expect_true("external" %in% vapply(data$operations, `[[`, "", "id"))
})

test_that("multiple and uncertain candidate writers are retained", {
  audit <- visualization_fixture()
  third <- audit$runtime$operations[[1L]]
  third$id <- "w3"
  third$run_id <- "run-c"
  third$status <- "failed"
  audit$runtime$runs[[3L]]$status <- "failed"
  audit$runtime$operations[[8L]] <- third
  version <- audit$runtime$versions[[2L]]
  version$id <- "v3"
  version$operation_id <- "w3"
  version$status <- "failed_write_state_uncertain"
  audit$runtime$versions[[5L]] <- version
  audit$runtime$dependencies[[1L]]$candidate_version_ids <- list("v1", "v3")
  data <- astr:::visualization_data(audit)
  expect_length(data$dependencies, 2L)
  expect_equal(vapply(data$dependencies, `[[`, "", "from"), c("run-a", "run-c"))
  expect_true(data$dependencies[[2L]]$uncertain)
  expect_equal(data$dependencies[[2L]]$writeStatus, "failed")
  audit$runtime$operations[[8L]]$status <- "returned"
  audit$runtime$versions[[5L]]$status <- "overlapping_writes_uncertain"
  expect_true(astr:::visualization_data(audit)$dependencies[[2L]]$uncertain)
  audit$runtime$operations[[2L]]$status <- "failed"
  expect_length(astr:::visualization_data(audit)$dependencies, 0L)
})

test_that("one network shares file nodes and preserves read, write, and device directions", {
  audit <- visualization_fixture()
  for (i in seq_along(audit$runtime$operations)) {
    run <- audit$runtime$operations[[i]]$run_id
    audit$runtime$operations[[i]]$source$path <- if (run == "run-a") {
      "pipeline/write.R"
    } else {
      "pipeline/read.R"
    }
  }
  audit$runtime$operations[[5L]]$source$path <- "/recorded/library/package.R"
  repeated <- audit$runtime$operations[[1L]]
  repeated$id <- "write-again"
  audit$runtime$operations[[8L]] <- repeated
  data <- astr:::visualization_data(audit)
  graph <- data$network
  scripts <- Filter(function(node) node$kind == "script", graph$nodes)
  files <- Filter(function(node) node$kind == "file", graph$nodes)
  expect_length(scripts, 4L)
  expect_length(files, 3L)
  shared <- Filter(
    function(node) identical(node$path, "results/shared.rds"),
    files
  )
  expect_length(shared, 1L)
  accesses <- Filter(function(edge) edge$fileId == shared[[1L]]$id, graph$edges)
  expect_length(accesses, 4L)
  write <- Filter(
    function(edge) edge$scriptId == "run:run-a" && edge$kind == "write",
    accesses
  )[[1L]]
  read <- Filter(
    function(edge) edge$scriptId == "run:run-b" && edge$kind == "read",
    accesses
  )[[1L]]
  expect_equal(write$from, "run:run-a")
  expect_equal(write$to, shared[[1L]]$id)
  expect_equal(write$operationIds, list("w1", "write-again"))
  expect_equal(read$from, shared[[1L]]$id)
  expect_equal(read$to, "run:run-b")
  device <- Filter(function(edge) edge$kind == "device", graph$edges)[[1L]]
  expect_true(device$uncertain)
  expect_equal(device$operationIds, list("plot"))
  expect_length(graph$layouts[["workspace-data"]], 6L)
  expect_length(graph$layouts[["all-data"]], 7L)
  ids <- vapply(graph$nodes, `[[`, "", "id")
  expect_false(anyDuplicated(ids) > 0L)
  for (layout in graph$layouts) {
    expect_true(all(vapply(
      layout,
      function(point) {
        point$id %in% ids && is.finite(point$x) && is.finite(point$y)
      },
      TRUE
    )))
    expect_false(anyDuplicated(vapply(layout, `[[`, "", "id")) > 0L)
  }
})

test_that("the network connects sourced scripts through files within one run", {
  audit <- visualization_fixture()
  audit$runtime$runs[[3L]]$script <- "pipeline/draw.R"
  audit$runtime$operations[[1L]]$source$path <- "/recorded/copy/pipeline/draw.R"
  audit$runtime$operations[[2L]]$run_id <- "run-a"
  audit$runtime$operations[[2L]]$source$path <- "pipeline/submit.R"
  audit$runtime$operations[[3L]]$source$path <- "pipeline/draw.R"
  audit$runtime$operations[[4L]]$source$path <- "pipeline/draw.R"
  code <- audit$runtime$operations[[2L]]
  code$id <- "source-draw"
  code$resource <- "code"
  code$source$path <- "pipeline/write.R"
  code$path$value <- code$path$resolved_path <-
    code$path$match_path <- "/recorded/copy/pipeline/draw.R"
  audit$runtime$operations[[8L]] <- code

  data <- astr:::visualization_data(audit)
  expect_length(data$runs, 4L)
  expect_equal(data$runs[[3L]]$status, "excluded")
  graph <- data$network
  edge_for <- function(id) {
    Filter(function(edge) id %in% edge$operationIds, graph$edges)[[1L]]
  }
  written <- edge_for("w1")
  read <- edge_for("r1")
  expect_equal(written$from, "run:run-c")
  expect_equal(written$operationIds, list("w1", "w2"))
  expect_equal(read$from, written$to)
  expect_equal(read$to, "source:pipeline/submit.R")
  expect_equal(edge_for("source-draw")$from, written$from)
  expect_equal(edge_for("source-draw")$to, "run:run-a")
  expect_equal(
    data$dependencies[[1L]][c("from", "to", "fromScript", "toScript", "versionId")],
    list(
      from = "run-a", to = "run-a",
      fromScript = "pipeline/draw.R", toScript = "pipeline/submit.R",
      versionId = "v1"
    )
  )
})

test_that("network keeps failed access attempts and does not merge unresolved path strings", {
  audit <- visualization_fixture()
  audit$runtime$operations[[2L]]$status <- "failed"
  unresolved <- audit$runtime$operations[[2L]]
  unresolved$path$match_path <- unresolved$path$resolved_path <- NULL
  unresolved$path$value <- "relative.rds"
  unresolved$path$identity <- "unresolved"
  unresolved$path$reason <- "working_directory_unknown"
  unresolved$path$scope <- "unknown"
  unresolved$id <- "unknown-a"
  audit$runtime$operations[[8L]] <- unresolved
  unresolved$id <- "unknown-b"
  audit$runtime$operations[[9L]] <- unresolved
  code <- audit$runtime$operations[[1L]]
  code$id <- "source-read"
  code$operation <- "read"
  code$resource <- "code"
  code$path$match_path <- "/recorded/copy/helper.R"
  audit$runtime$operations[[10L]] <- code
  graph <- astr:::visualization_data(audit)$network
  unknown <- Filter(
    function(node) identical(node$path, "relative.rds"),
    graph$nodes
  )
  expect_length(unknown, 2L)
  expect_true(all(vapply(unknown, function(node) !node$resolved, TRUE)))
  failed <- Filter(
    function(edge) "r1" %in% unlist(edge$operationIds),
    graph$edges
  )
  expect_length(failed, 1L)
  expect_true(failed[[1L]]$uncertain)
  code_id <- Filter(
    function(node) identical(node$path, "helper.R"),
    graph$nodes
  )[[1L]]$id
  expect_false(
    code_id %in% vapply(graph$layouts[["workspace-data"]], `[[`, "", "id")
  )
  expect_true(
    code_id %in% vapply(graph$layouts[["workspace-all"]], `[[`, "", "id")
  )
})

test_that("saved worktree runs are removed from HTML counts, evidence, and comparisons", {
  audit <- visualization_fixture()
  audit$runtime$runs[[1L]]$script <- ".worktrees/branch/pipeline/write.R"
  audit$runtime$runs[[3L]]$script <- "nested/.worktree/branch/archive/legacy.R"
  audit$runtime$issues <- list(
    list(code = "excluded_issue", run_id = "run-a"),
    list(code = "retained_issue", run_id = "run-b"),
    list(code = "global_issue")
  )
  baseline <- audit
  baseline$runtime$runs[[4L]]$script <- ".worktrees/old/not_started.R"
  output <- tempfile(fileext = ".html")
  write_visualization(audit, output, baseline = baseline)
  data <- embedded_visualization(output)
  expect_equal(
    vapply(data$runs, `[[`, "", "script"),
    c("pipeline/read.R", "not_started.R")
  )
  expect_equal(data$runs[[1L]]$order, 2L)
  expect_equal(data$runs[[1L]]$readFiles, 1L)
  expect_equal(data$runs[[1L]]$writeFiles, 1L)
  expect_equal(data$runs[[1L]]$before$script, "pipeline/read.R")
  expect_null(data$runs[[2L]]$before)
  expect_length(data$baselineOnly, 0L)
  expect_length(data$dependencies, 0L)
  expect_length(data$overwrites, 0L)
  expect_true(all(vapply(
    data$operations,
    function(op) op$runId == "run-b",
    TRUE
  )))
  expect_false(any(vapply(
    data$network$nodes,
    function(node) identical(node$runId, "run-a") ||
      identical(node$runId, "run-c"),
    TRUE
  )))
  expect_true(all(vapply(
    data$network$edges,
    function(edge) all(
      unlist(edge$operationIds) %in% vapply(data$operations, `[[`, "", "id")
    ),
    TRUE
  )))
  expect_equal(
    vapply(data$issues, `[[`, "", "code"),
    c("retained_issue", "global_issue")
  )

  audit$runtime$runs[[1L]]$script <- "pipeline/write.R"
  audit$runtime$runs[[2L]]$script <- ".worktree/branch/pipeline/read.R"
  expect_length(astr:::visualization_data(audit)$dependencies, 0L)
  audit$runtime$runs[[1L]]$script <- ".worktrees-backup/write.R"
  audit$runtime$runs[[2L]]$script <- ".worktree.R"
  expect_length(astr:::visualization_data(audit)$dependencies, 1L)
})

test_that("comparison uses script paths and preserves absent or changed counterparts", {
  audit <- visualization_fixture()
  baseline <- visualization_fixture()
  baseline$schema_version <- "0.4.0"
  baseline$runtime$runs <- baseline$runtime$runs[c(3L, 1L)]
  baseline$runtime$runs[[1L]]$id <- "other-a"
  baseline$runtime$runs[[2L]]$id <- "other-b"
  baseline$runtime$runs[[2L]]$status <- "failed"
  baseline$runtime$runs[[2L]]$source_md5 <- "changed"
  baseline$runtime$runs[[2L]]$args <- list("different")
  extra <- baseline$runtime$runs[[1L]]
  extra$id <- "removed"
  extra$script <- "removed.R"
  baseline$runtime$runs[[3L]] <- extra
  data <- astr:::visualization_data(audit, baseline)
  expect_equal(data$runs[[1L]]$before$id, "other-b")
  expect_equal(data$runs[[1L]]$before$status, "failed")
  expect_equal(data$runs[[1L]]$sourceComparison, "changed")
  expect_true(data$runs[[1L]]$settingsChanged)
  expect_null(data$runs[[2L]]$before)
  expect_equal(data$baselineOnly, list("removed.R"))
  expect_true(data$baseline)
  expect_false(astr:::visualization_data(audit)$baseline)
})

test_that("HTML is standalone, preserves exact data, and needs no project or logs", {
  audit <- visualization_fixture()
  input <- tempfile(fileext = ".json")
  write_audit(audit, input)
  original <- tools::md5sum(input)
  output <- file.path(tempfile("astr-html-"), "report.html")
  value <- write_visualization(input, output)
  expect_identical(value, normalizePath(output, winslash = "/"))
  data <- embedded_visualization(output)
  expect_equal(data$runs[[1L]]$seconds, 1.125)
  expect_equal(data$project, "project")
  expect_equal(data$dependencies[[1L]]$readOperation, "r1")
  expect_null(data$runs[[4L]]$seconds)
  expect_identical(tools::md5sum(input), original)
  expect_false(dir.exists("/recorded/project"))
  write_visualization(audit, output, baseline = input)
  compared <- embedded_visualization(output)
  expect_false(any(vapply(compared$runs, `[[`, TRUE, "settingsChanged")))
  expect_true(all(vapply(
    compared$runs,
    function(run) run$sourceComparison == "same",
    TRUE
  )))
  write_visualization(audit, output, title = "Different project")
  expect_equal(embedded_visualization(output)$title, "Different project")
  html <- paste(readLines(output, warn = FALSE), collapse = "\n")
  expect_false(grepl('<script[^>]+src=|<link[^>]+href=', html))
  expect_match(html, "connect-src 'none'", fixed = TRUE)
})

test_that("recorded strings cannot break out of the embedded JSON", {
  audit <- visualization_fixture()
  hostile <- '</script><script>throw new Error("must not execute")</script>&日本語'
  audit$runtime$runs[[2L]]$reason <- hostile
  audit$runtime$runs[[1L]]$script <- paste0("dir/", hostile, ".R")
  output <- tempfile(fileext = ".html")
  write_visualization(audit, output, title = hostile)
  data <- embedded_visualization(output)
  expect_identical(data$title, hostile)
  expect_identical(data$runs[[2L]]$reason, hostile)
  expect_identical(data$runs[[1L]]$script, paste0("dir/", hostile, ".R"))
  html <- paste(readLines(output, warn = FALSE), collapse = "\n")
  expect_false(grepl(hostile, html, fixed = TRUE))
})

test_that("empty and partially observed audits retain their state", {
  audit <- visualization_fixture()
  audit$status <- "partial"
  for (field in c(
    "runs",
    "operations",
    "files",
    "versions",
    "dependencies",
    "overwrites"
  )) {
    audit$runtime[[field]] <- list()
  }
  audit$runtime$issues <- list(list(
    code = "observer_failed",
    message = "example"
  ))
  output <- tempfile(fileext = ".html")
  write_visualization(audit, output)
  data <- embedded_visualization(output)
  expect_length(data$runs, 0L)
  expect_length(data$dependencies, 0L)
  expect_equal(data$status, "partial")
  expect_equal(data$issues[[1L]]$code, "observer_failed")
})

test_that("invalid references and unsafe output destinations fail before replacement", {
  audit <- visualization_fixture()
  input <- tempfile(fileext = ".json")
  write_audit(audit, input)
  original <- tools::md5sum(input)
  expect_error(write_visualization(input, input), "must not overwrite")
  expect_identical(tools::md5sum(input), original)
  output <- tempfile(fileext = ".html")
  writeLines("keep", output)
  expect_error(
    write_visualization(audit, input, baseline = input),
    "must not overwrite"
  )
  expect_identical(tools::md5sum(input), original)
  expect_error(
    write_visualization(audit, output, baseline = audit_project(project())),
    "same mode"
  )
  expect_error(write_visualization(list(), output), "runtime audit")
  expect_error(write_visualization(audit, output, title = ""), "nonempty")
  broken <- audit
  broken$runtime$runs[[2L]]$script <- broken$runtime$runs[[1L]]$script
  expect_error(write_visualization(broken, output), "duplicate script")
  broken <- audit
  broken$runtime$dependencies[[1L]]$candidate_version_ids <- list("missing")
  expect_error(write_visualization(broken, output), "Missing version reference")
  broken <- audit
  broken$runtime$operations[[1L]]$run_id <- "missing"
  expect_error(write_visualization(broken, output), "Missing run reference")
  expect_identical(readLines(output), "keep")
})

test_that("the installed CLI generates HTML without re-running targets", {
  audit <- visualization_fixture()
  input <- tempfile(fileext = ".json")
  write_audit(audit, input)
  output <- tempfile(fileext = ".html")
  entry <- system.file("exec", "astr", package = "astr", mustWork = TRUE)
  invoke <- function(args) {
    result <- processx::run(
      file.path(R.home("bin"), "Rscript"),
      c("--vanilla", entry, args),
      error_on_status = FALSE
    )
    result
  }
  result <- invoke(c(
    "visualize",
    input,
    "--output",
    output,
    "--baseline",
    input,
    "--title",
    "A second project"
  ))
  expect_equal(result$status, 0L)
  expect_equal(trimws(result$stdout), normalizePath(output, winslash = "/"))
  expect_identical(result$stderr, "")
  expect_equal(embedded_visualization(output)$title, "A second project")
  expect_true(embedded_visualization(output)$baseline)
  expect_equal(invoke(c("visualize", input))$status, 2L)
  expect_equal(
    invoke(c("visualize", input, "--output", output, "--strict"))$status,
    2L
  )
  expect_equal(
    invoke(c(
      "visualize",
      input,
      "--output",
      output,
      "--output",
      output
    ))$status,
    2L
  )
})

test_that("saved static audits render candidates, uncertainty and changes", {
  root <- project(list("main.R" = c('readRDS("a.rds")', 'readRDS(dynamic_path)')))
  base <- audit_project(root)
  writeLines('saveRDS(1, "a.rds")', file.path(root, "producer.R"))
  input <- tempfile(fileext = ".json")
  output <- tempfile(fileext = ".html")
  on.exit(unlink(c(input, output)))
  write_audit(audit_project(root), input)
  write_visualization(input, output, baseline = base, title = "<static>")
  html <- paste(readLines(output, encoding = "UTF-8"), collapse = "\n")
  for (value in c("&lt;static&gt;", "依存候補", "producer.R", "dynamic_path", "監査の差分", "added")) {
    expect_match(html, value, fixed = TRUE)
  }
})

test_that("static visualization distinguishes cycles, policy verdicts and ambiguous differences", {
  root <- project(list(
    "a.R" = c('readRDS("b.rds")', rep('saveRDS(1, "a.rds")', 2L)),
    "b.R" = c('readRDS("a.rds")', 'saveRDS(1, "b.rds")'),
    ".astr/policy.json" = '{"readonly":["a.rds"]}'
  ))
  base <- audit_project(root)
  writeLines(c('readRDS("b.rds")', rep('saveRDS(1, "a.rds")', 3L)), file.path(root, "a.R"))
  output <- tempfile(fileext = ".html")
  on.exit(unlink(output))
  write_visualization(audit_project(root), output, baseline = base)
  html <- paste(readLines(output, encoding = "UTF-8"), collapse = "\n")
  for (value in c("循環候補", "cycle:1", "判定の詳細", "readonly_write", "not_holds",
                  "class=\"unmatched\"", "対応先を特定できない")) {
    expect_match(html, value, fixed = TRUE)
  }
})
