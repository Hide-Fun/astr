finding_codes <- function(result) vapply(result$findings, `[[`, "", "code")

test_that("cycle screening matches strong components with parallel and disconnected edges", {
  dag <- rbind(c("b", "a"), c("c", "b"), c("c", "b"), c("a", "z"), c("f", "d"))
  expect_null(cycle_membership(dag))
  for (extra in list(c("a", "c"), c("f", "f"), c("d", "f"), c("z", "b"))) {
    edges <- rbind(dag, extra)
    graph <- igraph::graph_from_edgelist(edges, directed = TRUE)
    expect_identical(cycle_membership(edges), igraph::components(graph, mode = "strong")$membership)
  }
})

test_that("dependencies preserve every writer and keep existing state separate", {
  root <- project(list(
    "make.R" = 'saveRDS(x, "fit.rds")',
    "archive/old.R" = 'saveRDS(y, "./fit.rds")',
    "use.R" = 'readRDS("fit.rds")',
    "fit.rds" = "preexisting output",
    "unreferenced.txt" = "keep"
  ))
  result <- audit_project(root)
  expect_length(result$graph$dependencies, 1L)
  dependency <- result$graph$dependencies[[1L]]
  expect_equal(dependency$input_status, "producer_candidates")
  expect_length(dependency$producers, 2L)
  file <- result$graph$files[[1L]]
  expect_true(file$state$exists)
  expect_equal(file$identity, "existing_realpath")
  expect_length(file$paths, 2L)
  conflict <- Filter(
    function(x) x$code == "multiple_writer_candidates",
    result$findings
  )[[1L]]
  expect_equal(conflict$scripts, list("archive/old.R", "make.R"))
  expect_length(conflict$io_ids, 2L)
  expect_false("existing_external_input" %in% finding_codes(result))
  expect_true("unreferenced.txt" %in% vapply(result$files, `[[`, "", "path"))
  expect_equal(readLines(file.path(root, "fit.rds")), "preexisting output")
})

test_that("existing external inputs and missing inputs are distinguished", {
  root <- project(list(
    "main.R" = c('read.csv("raw.csv")', 'readRDS("missing.rds")'),
    "raw.csv" = "value"
  ))
  result <- audit_project(root)
  expect_equal(
    vapply(result$graph$dependencies, `[[`, "", "input_status"),
    c("existing_external_input", "missing_input")
  )
  expect_equal(
    vapply(Filter(function(finding) finding$determination == "holds", result$findings),
           `[[`, "", "severity"),
    c("info", "warning")
  )
  expect_false(result$graph$files[[2L]]$state$exists)
  expect_equal(result$graph$files[[2L]]$identity, "prospective_path")
  expect_equal(result$summary$warning_findings, 1L)
  expect_false(file.exists(file.path(root, "missing.rds")))
})

test_that("prospective nested outputs connect without creating directories", {
  root <- project(list(
    "make.R" = 'saveRDS(x, "results/sub/fit.rds")',
    "use.R" = 'readRDS("./results/sub/fit.rds")'
  ))
  result <- audit_project(root)
  expect_length(result$graph$files, 1L)
  expect_equal(result$graph$files[[1L]]$identity, "prospective_path")
  expect_length(result$graph$dependencies[[1L]]$producers, 1L)
  expect_false("missing_input" %in% finding_codes(result))
  expect_false(dir.exists(file.path(root, "results")))
})

test_that("cycles retain their evidence and do not absorb one-way downstream users", {
  root <- project(list(
    "a.R" = c('x <- readRDS("b.rds")', 'saveRDS(x, "a.rds")'),
    "b.R" = c('x <- readRDS("a.rds")', 'saveRDS(x, "b.rds")'),
    "c.R" = 'readRDS("a.rds")'
  ))
  result <- audit_project(root)
  expect_length(result$graph$cycles, 1L)
  cycle <- result$graph$cycles[[1L]]
  expect_equal(cycle$scripts, list("a.R", "b.R"))
  expect_length(cycle$dependency_ids, 2L)
  finding <- Filter(
    function(x) x$code == "dependency_cycle_candidate",
    result$findings
  )[[1L]]
  expect_equal(finding$cycle_ids, list(cycle$id))
  expect_length(finding$file_ids, 2L)
  expect_length(finding$io_ids, 4L)
})

test_that("an acyclic chain and a local update are not inter-script cycles", {
  root <- project(list(
    "a.R" = 'saveRDS(x, "a.rds")',
    "b.R" = c('x <- readRDS("a.rds")', 'saveRDS(x, "b.rds")'),
    "c.R" = 'readRDS("b.rds")',
    "update.R" = c('x <- readRDS("state.rds")', 'saveRDS(x, "state.rds")')
  ))
  result <- audit_project(root)
  expect_length(result$graph$cycles, 0L)
  expect_equal(finding_codes(result)[!vapply(result$findings, function(finding) {
    identical(finding$resolves_with$input, "policy")
  }, logical(1))], "same_script_read_write")
  expect_equal(result$summary$warning_findings, 0L)
})

test_that("source references connect code without inventing producers", {
  root <- project(list("a.R" = 'source("b.R")', "b.R" = 'source("a.R")'))
  result <- audit_project(root)
  expect_equal(
    vapply(result$graph$dependencies, `[[`, "", "source_script"),
    c("b.R", "a.R")
  )
  expect_true(all(vapply(
    result$graph$dependencies,
    function(x) length(x$producers) == 0L,
    logical(1)
  )))
  expect_equal(result$graph$cycles[[1L]]$scripts, list("a.R", "b.R"))
  self <- project(list("self.R" = 'source("self.R")'))
  expect_equal(audit_project(self)$graph$cycles[[1L]]$scripts, list("self.R"))
})

test_that("inactive, deferred, and quoted writes cannot supply an active input", {
  root <- project()
  target <- file.path(root, "shared.rds")
  writeLines(
    c(
      sprintf('if (FALSE) saveRDS(x, "%s")', target),
      sprintf('f <- function() saveRDS(x, "%s")', target),
      sprintf('quote(saveRDS(x, "%s"))', target),
      'readRDS("shared.rds")'
    ),
    file.path(root, "main.R")
  )
  result <- audit_project(root)
  expect_length(result$graph$accesses, 4L)
  expect_equal(
    vapply(result$graph$accesses, `[[`, logical(1), "contributes"),
    c(FALSE, FALSE, FALSE, TRUE)
  )
  expect_equal(
    vapply(result$graph$accesses[1:3], `[[`, "", "reason"),
    c("inactive_code", "function_not_called", "quoted_code")
  )
  expect_length(result$graph$dependencies[[1L]]$producers, 0L)
  expect_setequal(
    finding_codes(result),
    c("missing_input", "unreferenced_definition", "not_contributing_to_target")
  )
})

test_that("repeated visits to one writing location do not become multiple writers", {
  root <- project(list(
    "main.R" = c('for (i in 1:2) saveRDS(x, "same.rds")', 'readRDS("same.rds")')
  ))
  result <- audit_project(root)
  expect_length(result$graph$dependencies[[1L]]$producers, 2L)
  expect_false("multiple_writer_candidates" %in% finding_codes(result))
  expect_length(result$graph$cycles, 0L)
})

test_that("unresolved paths are retained without fabricated file nodes", {
  root <- project(list(
    "main.R" = c(
      'if (flag) p <- "known.rds" else p <- unknown',
      'readRDS(p)',
      'saveRDS(x, other)'
    )
  ))
  result <- audit_project(root)
  expect_length(result$graph$files, 1L)
  expect_length(result$graph$dependencies, 1L)
  expect_equal(result$graph$unresolved_io_ids, lapply(result$io, `[[`, "id"))
  expect_length(result$graph$dependencies[[1L]]$producers, 0L)
})

test_that("realpaths resolve symbolic parents and external scope conservatively", {
  skip_on_os("windows")
  outside <- project(list("deep/fit.rds" = "data"))
  root <- project(list(
    "make.R" = 'saveRDS(x, "link/new.rds")',
    "use.R" = sprintf('readRDS("%s/deep/new.rds")', outside),
    "parent.R" = 'readRDS("link/../fit.rds")'
  ))
  expect_true(file.symlink(file.path(outside, "deep"), file.path(root, "link")))
  result <- audit_project(root)
  files <- result$graph$files
  expect_length(files, 2L)
  expect_true(all(vapply(
    files,
    function(x) x$scope == "outside_root",
    logical(1)
  )))
  expect_true(
    file.path(outside, "fit.rds") %in% vapply(files, `[[`, "", "match_path")
  )
  linked <- Filter(
    function(x) x$input_status == "producer_candidates",
    result$graph$dependencies
  )
  expect_length(linked, 1L)
  expect_length(linked[[1L]]$producers, 1L)
  expect_false(file.exists(file.path(outside, "deep", "new.rds")))
})

test_that("broken links and unknown parent traversal do not become proven path matches", {
  skip_on_os("windows")
  root <- project(list(
    "main.R" = c(
      'saveRDS(x, "broken")',
      'readRDS("broken")',
      'readRDS("not-created/../x.rds")'
    )
  ))
  expect_true(file.symlink("absent", file.path(root, "broken")))
  result <- audit_project(root)
  expect_equal(
    vapply(result$graph$files, `[[`, "", "identity"),
    rep("unresolved", 2L)
  )
  expect_equal(
    vapply(result$graph$files, `[[`, "", "reason"),
    c("symlink_target_unresolved", "missing_parent_component")
  )
  expect_length(result$graph$dependencies, 0L)
  expect_length(result$graph$unresolved_io_ids, 3L)
  expect_false(any(vapply(
    result$graph$accesses,
    `[[`,
    logical(1),
    "contributes"
  )))
})

test_that("graph and finding references survive JSON and remain deterministic", {
  root <- project(list(
    "a.R" = 'saveRDS(x, "shared.rds")',
    "b.R" = 'saveRDS(x, "shared.rds")',
    "c.R" = 'readRDS("shared.rds")'
  ))
  result <- audit_project(root)
  output <- tempfile(fileext = ".json")
  write_audit(result, output)
  parsed <- jsonlite::fromJSON(output, simplifyVector = FALSE)
  expect_equal(parsed$schema_version, "0.5.0")
  access_ids <- vapply(parsed$graph$accesses, `[[`, "", "id")
  io_ids <- vapply(parsed$io, `[[`, "", "id")
  expect_true(all(vapply(
    parsed$graph$accesses,
    function(x) x$io_id %in% io_ids,
    logical(1)
  )))
  expect_true(all(
    unlist(parsed$graph$dependencies[[1L]]$producers) %in% access_ids
  ))
  expect_true(all(unlist(parsed$findings[[1L]]$access_ids) %in% access_ids))
  expect_identical(audit_project(root), result)
  empty <- audit_project(project())
  expect_identical(empty$graph$files, list())
  expect_identical(empty$graph$dependencies, list())
  expect_identical(empty$findings, list())
})

test_that("filesystem inspection failures preserve path evidence and remaining inputs", {
  long <- paste(rep("x", 11000L), collapse = "")
  root <- project(list(
    "main.R" = c(paste0('readRDS("', long, '")'), 'readRDS("raw.rds")'),
    "raw.rds" = "existing input"
  ))
  result <- audit_project(root)
  expect_equal(result$io[[1L]]$path$literal, long)
  expect_length(result$graph$files, 2L)
  expect_equal(
    utils::tail(result$graph$dependencies, 1L)[[1L]]$input_status,
    "existing_external_input"
  )
  if (result$graph$files[[1L]]$identity == "unresolved") {
    expect_true("file_identity_unresolved" %in% finding_codes(result))
    expect_true(result$io[[1L]]$id %in% unlist(result$graph$unresolved_io_ids))
  }
})

test_that("graph evaluations preserve finding keys and expose three determinations", {
  root <- project(list(
    "main.R" = c(
      'saveRDS(1, "shared.rds")',
      'saveRDS(2, "shared.rds")',
      'saveRDS(3, "single.rds")',
      'readRDS("folder")'
    )
  ))
  dir.create(file.path(root, "folder"))
  expected <- audit_project(root)
  verdict <- function(code, value) {
    Filter(function(x) x$code == code && x$determination == value,
      expected$evaluations
    )
  }
  expect_length(verdict("multiple_writer_candidates", "holds"), 1L)
  expect_length(verdict("multiple_writer_candidates", "not_holds"), 1L)
  unknown <- verdict("input_state_unknown", "undetermined")[[1L]]
  expect_identical(unknown$blocking[[1L]]$reason, "input_state_unknown")
  pointer <- strsplit(unknown$resolves_with$pointer, "/", fixed = TRUE)[[1L]]
  expect_identical(pointer[c(2L, 3L, 5L)], c("graph", "files", "state"))
  expect_identical(
    expected$graph$files[[as.integer(pointer[[4L]]) + 1L]]$state$type,
    "directory"
  )
  expect_true(all(vapply(expected$findings, `[[`, "", "key") %in%
    vapply(expected$evaluations, `[[`, "", "key")))
  expect_false(any(vapply(expected$findings, `[[`, "", "determination") == "not_holds"))
  path <- file.path(root, "main.R")
  writeLines(c("# line shift", readLines(path)), path)
  actual <- audit_project(root)
  expect_identical(
    vapply(actual$findings, `[[`, "", "key"),
    vapply(expected$findings, `[[`, "", "key")
  )
  expect_identical(actual$evaluations, expected$evaluations)
  cat('saveRDS(4, "shared.rds")\n', file = path, append = TRUE)
  updated <- audit_project(root)
  writers <- function(audit) {
    Filter(function(x) x$code == "multiple_writer_candidates", audit$findings)
  }
  expect_false(identical(writers(expected)[[1L]]$key, writers(updated)[[1L]]$key))
})
