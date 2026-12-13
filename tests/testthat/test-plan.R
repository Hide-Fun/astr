test_that("planning orders unique top-level dependencies without executing targets", {
  root <- project(list(
    "a-use.R" = 'x <- readRDS("fit.rds")',
    "z-make.R" = 'saveRDS(1, "fit.rds")',
    "archive/old.R" = 'writeLines("archive", "old.txt")'
  ))
  plan <- plan_audit(root)
  expect_equal(
    vapply(plan$runs, `[[`, "", "script"),
    c("archive/old.R", "z-make.R", "a-use.R")
  )
  expect_length(plan$ordering$used_dependency_ids, 1L)
  expect_false(file.exists(file.path(root, "fit.rds")))
  expect_false(file.exists(file.path(root, "old.txt")))
  expect_equal(plan$execution$protection, astr:::runtime_plan_protection())
  expect_equal(plan$execution$startup_flags, list("--vanilla"))
  expect_identical(plan_audit(root), plan)
})

test_that("ambiguous, conditional, and custom-directory dependencies do not fix order", {
  root <- project(list(
    "a-read.R" = 'readRDS("x.rds")',
    "b-write.R" = 'saveRDS(1, "x.rds")',
    "c-write.R" = 'saveRDS(2, "x.rds")'
  ))
  plan <- plan_audit(root)
  expect_length(plan$ordering$used_dependency_ids, 0L)
  expect_true(
    "multiple_producers" %in%
      vapply(plan$ordering$ignored_dependencies, `[[`, "", "reason")
  )
  conditional <- project(list(
    "a-read.R" = 'readRDS("x.rds")',
    "z-write.R" = 'if (flag) saveRDS(1, "x.rds")'
  ))
  expect_length(plan_audit(conditional)$ordering$used_dependency_ids, 0L)
  changed <- project(list(
    "a-read.R" = 'readRDS("x.rds")',
    "z-write.R" = 'saveRDS(1, "x.rds")'
  ))
  dir.create(file.path(changed, "sub"))
  plan <- plan_audit(
    changed,
    settings = list("z-write.R" = list(working_directory = "sub"))
  )
  expect_length(plan$ordering$used_dependency_ids, 0L)
  expect_equal(
    plan$ordering$ignored_dependencies[[1L]]$reason,
    "writer_working_directory_differs_from_static_root"
  )
})

test_that("worktree copies do not enter plans or execution workspaces", {
  root <- project(list(
    "main.R" = 'saveRDS(1, "fit.rds")',
    ".worktrees/branch/duplicate.R" = 'saveRDS(2, "fit.rds")',
    "nested/.worktree/branch/duplicate.R" = 'saveRDS(3, "fit.rds")',
    "archive/old.R" = 'readRDS("fit.rds")',
    "input.csv" = "value"
  ))
  plan <- plan_audit(root)
  expect_equal(
    vapply(plan$runs, `[[`, "", "script"),
    c("main.R", "archive/old.R")
  )
  expect_length(plan$ordering$used_dependency_ids, 1L)
  workspace <- tempfile("astr-copy-")
  on.exit(unlink(workspace, recursive = TRUE), add = TRUE)
  astr:::copy_execution_workspace(
    root,
    workspace,
    unlist(plan$audit$configuration$exclude)
  )
  expect_false(dir.exists(file.path(workspace, ".worktrees")))
  expect_false(dir.exists(file.path(workspace, "nested/.worktree")))
  expect_true(file.exists(file.path(workspace, "archive/old.R")))
  expect_equal(readLines(file.path(workspace, "input.csv")), "value")
  expect_true(file.exists(file.path(root, ".worktrees/branch/duplicate.R")))
})

test_that("cycles keep a stable internal order and explicit order includes all targets", {
  root <- project(list(
    "a.R" = c('readRDS("b.rds")', 'saveRDS(1, "a.rds")'),
    "b.R" = c('readRDS("a.rds")', 'saveRDS(1, "b.rds")'),
    "c.R" = 'readRDS("a.rds")'
  ))
  plan <- plan_audit(root)
  expect_equal(vapply(plan$runs, `[[`, "", "script"), c("a.R", "b.R", "c.R"))
  expect_equal(plan$ordering$cycle_groups, list(list("a.R", "b.R")))
  explicit <- plan_audit(root, order = c("c.R", "b.R", "a.R"))
  expect_equal(
    vapply(explicit$runs, `[[`, "", "script"),
    c("c.R", "b.R", "a.R")
  )
  expect_equal(explicit$ordering$method, "explicit")
  expect_length(explicit$ordering$used_dependency_ids, 0L)
  expect_error(plan_audit(root, order = "a.R"), "every planned script")
  expect_error(plan_audit(root, order = c("a.R", "a.R")), "without duplicates")
})

test_that("plan settings, exclusions, parse errors, and unavailable sources survive JSON", {
  root <- project(list("main.R" = 'stop("not run")', "broken.R" = 'saveRDS('))
  plan <- plan_audit(
    root,
    include = "missing.R",
    skip = "main.R",
    timeout = 7,
    settings = list("main.R" = list(args = c("alpha space", "--flag")))
  )
  expect_equal(
    vapply(plan$runs, `[[`, "", "status"),
    c("planned", "excluded", "unavailable")
  )
  expect_equal(plan$runs[[2L]]$args, list("alpha space", "--flag"))
  output <- tempfile(fileext = ".json")
  write_plan(plan, output)
  saved <- jsonlite::fromJSON(output, simplifyVector = FALSE)
  expect_equal(saved$type, "execution_plan")
  expect_equal(saved$runs[[1L]]$timeout_seconds, 7)
  expect_equal(saved$audit$scripts[[1L]]$status, "parse_error")
  expect_length(plan_audit(project())$runs, 0L)
  expect_error(plan_audit(root, timeout = Inf), "positive finite")
  expect_error(
    plan_audit(
      root,
      settings = list("main.R" = list(working_directory = ".."))
    ),
    "root-relative"
  )
  expect_error(
    plan_audit(root, settings = list("main.R" = list(unknown = TRUE))),
    "support only"
  )
})

test_that("entrypoint planning keeps sourced helpers out of standalone runs", {
  root <- project(list(
    "main.R" = 'source("helper.R")',
    "helper.R" = 'x <- 1'
  ))
  dir.create(file.path(root, ".astr"))
  writeLines('{"entrypoints":["main.R"]}', file.path(root, ".astr", "policy.json"))
  plan <- plan_audit(root, entrypoints_only = TRUE)
  expect_identical(plan$runs[[1L]]$script, "main.R")
  expect_identical(plan$runs[[1L]]$status, "planned")
  expect_identical(plan$runs[[2L]]$reason, "not_an_entrypoint")
  expect_true(all(vapply(plan_audit(root)$runs, function(run) run$status == "planned", logical(1))))
  expect_silent(validate_execution_plan(plan))
})

test_that("execution protection fails closed on an incompatible platform", {
  expect_error(
    astr:::runtime_protection_backend("macos_write_restricted", platform = "Linux"),
    "requires the protection backend"
  )
  expect_error(
    astr:::runtime_protection_backend("unknown", platform = "Darwin"),
    "requires the protection backend"
  )
})

test_that("Linux plans name the bubblewrap protection backend", {
  expect_identical(astr:::runtime_plan_protection("Linux"), "linux_bubblewrap")
  expect_identical(astr:::runtime_plan_protection("Darwin"), "macos_write_restricted")
  plan <- plan_audit(project())
  plan$execution$protection <- "linux_bubblewrap"
  expect_silent(astr:::validate_execution_plan(plan))
})
