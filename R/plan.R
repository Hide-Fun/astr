plan_characters <- function(value, label) {
  if (
    is.list(value) &&
      all(vapply(
        value,
        function(x) is.character(x) && length(x) == 1L,
        logical(1)
      ))
  ) {
    value <- unlist(value, use.names = FALSE) %or% character()
  }
  if (!is.character(value) || anyNA(value)) {
    stop(label, " must contain strings.", call. = FALSE)
  }
  value
}

plan_working_directory <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path)) {
    stop(
      "Each working directory must be one root-relative path.",
      call. = FALSE
    )
  }
  if (identical(path, ".")) {
    return(path)
  }
  relative_spec(path, "working directory")
}

dependency_order <- function(audit, scripts, settings) {
  io <- audit$io
  names(io) <- vapply(io, `[[`, "", "id")
  accesses <- audit$graph$accesses
  names(accesses) <- vapply(accesses, `[[`, "", "id")
  edges <- list()
  used <- ignored <- list()
  eligible <- function(record) {
    !length(record$context) &&
      is.null(record$path$reason) &&
      record$path$resolution %in% c("literal", "resolved")
  }
  for (dependency in audit$graph$dependencies) {
    reader <- accesses[[dependency$reader]]
    producer_ids <- unique(vapply(
      accesses[unlist(dependency$producers)],
      `[[`,
      "",
      "io_id"
    ))
    reader_wd <- settings[[reader$script]]$working_directory %or% "."
    reason <- if (!identical(reader_wd, ".")) {
      "reader_working_directory_differs_from_static_root"
    } else if (!eligible(io[[reader$io_id]])) {
      "reader_not_unconditional_single_path"
    } else if (!length(producer_ids)) {
      "no_known_producer"
    } else if (length(producer_ids) != 1L) {
      "multiple_producers"
    } else {
      NULL
    }
    if (is.null(reason)) {
      writer <- io[[producer_ids]]
      writer_wd <- settings[[writer$script]]$working_directory %or% "."
      if (!identical(writer_wd, ".")) {
        reason <- "writer_working_directory_differs_from_static_root"
      } else if (!eligible(writer)) {
        reason <- "writer_not_unconditional_single_path"
      } else if (!all(c(writer$script, reader$script) %in% scripts)) {
        reason <- "producer_or_reader_not_planned"
      } else if (writer$script == reader$script) {
        reason <- "same_script_dependency"
      }
    }
    if (is.null(reason)) {
      edges[[length(edges) + 1L]] <- c(writer$script, reader$script)
      used[[length(used) + 1L]] <- dependency$id
    } else {
      ignored[[length(ignored) + 1L]] <- list(
        dependency_id = dependency$id,
        reason = reason
      )
    }
  }
  if (!length(scripts)) {
    return(list(
      scripts = character(),
      used = used,
      ignored = ignored,
      cycles = list()
    ))
  }
  pairs <- if (length(edges)) {
    do.call(rbind, edges)
  } else {
    matrix(character(), ncol = 2L)
  }
  graph <- igraph::graph_from_data_frame(
    data.frame(from = pairs[, 1L], to = pairs[, 2L]),
    directed = TRUE,
    vertices = data.frame(name = scripts)
  )
  membership <- igraph::components(graph, mode = "strong")$membership
  groups <- lapply(split(names(membership), membership), sort, method = "radix")
  remaining <- names(groups)
  ordered <- character()
  while (length(remaining)) {
    incoming <- if (nrow(pairs)) {
      cbind(
        as.character(membership[pairs[, 1L]]),
        as.character(membership[pairs[, 2L]])
      )
    } else {
      matrix(character(), ncol = 2L)
    }
    active <- if (nrow(incoming)) {
      incoming[, 1L] != incoming[, 2L] & incoming[, 1L] %in% remaining
    } else {
      logical()
    }
    ready <- setdiff(remaining, incoming[active, 2L])
    chosen <- ready[order(
      vapply(groups[ready], `[[`, "", 1L),
      method = "radix"
    )][[1L]]
    ordered <- c(ordered, groups[[chosen]])
    remaining <- setdiff(remaining, chosen)
  }
  list(
    scripts = ordered,
    used = used,
    ignored = ignored,
    cycles = unname(lapply(Filter(function(x) length(x) > 1L, groups), as.list))
  )
}

#' Create an Explicit Execution Plan Without Running Target Code
#'
#' @description
#' Runs static analysis and builds a serializable plan. Target code is not executed.
#'
#' @param root Existing project directory.
#'
#' @param include Additional root-relative scripts, as for \code{audit_project()}.
#'
#' @param exclude Root-relative files or directory prefixes excluded from discovery and the working copy.
#'
#' @param max_expansions Static-analysis expansion limit, as for \code{audit_project()}.
#' @param min_block_tokens Structural block length, as for \code{audit_project()}.
#' @param cache,cache_limit,jobs Summary cache and worker settings.
#' @param entrypoints_only Plan standalone runs only for scripts declared in policy entrypoints.
#' @param equivalence_levels Structural comparison levels, as for \code{audit_project()}.
#' @param launch Optional static launch declarations. Declared arguments and
#'   working directories also apply to the corresponding planned scripts.
#'
#' @param order Optional explicit order containing every planned script exactly once.
#'
#' @param skip Discovered script paths to mark as explicitly excluded from execution.
#'
#' @param settings Named list keyed by script path. Each entry may contain \code{working_directory}, a root-relative directory or \code{"."}, and \code{args}, a character vector.
#'
#' @param timeout Positive finite time limit in seconds per process, starting at launch. Cleanup time is included in the reported elapsed time.
#'
#' @param rscript Path to the Rscript executable.
#'
#' @param library_paths Existing library directories to use in each worker.
#'
#' @details
#' Automatic order uses only unconditional top-level operations with one path and
#' one known producer, with the project root as the initial working directory.
#' Strongly connected components keep a stable internal order; other ties use
#' root-relative path order. Unused constraints and their reasons remain in the plan.
#' Source references alone do not impose producer order. Explicit order takes priority.
#'
#' Each planned script runs once in a separate Rscript process when \code{run_audit()}
#' is explicitly called. The launcher uses \code{--vanilla}, closed standard input,
#' specified libraries, and parsed source expressions in the global environment.
#' It is not identical to an uninstrumented Rscript invocation. Environment values
#' are inherited but not recorded wholesale. Runtime requires platform-specific write and network
#' restrictions; planning itself does not require a runtime sandbox.
#'
#' @returns
#' An execution plan containing the static audit, execution conditions, ordering evidence, and per-script entries.
#'
#' @seealso
#' \code{write_plan()}, \code{run_audit()}, \code{audit_project()}
#'
#' @examples
#' root <- tempfile("astr-plan-")
#' dir.create(root)
#' writeLines('saveRDS(1, "fit.rds")', file.path(root, "make.R"))
#' plan <- plan_audit(root)
#' plan$runs[[1]]$status
#' unlink(root, recursive = TRUE)
#'
#' @export
plan_audit <- function(
  root = ".",
  include = character(),
  exclude = character(),
  max_expansions = 100L,
  order = character(),
  skip = character(),
  settings = list(),
  timeout = 60,
  rscript = file.path(R.home("bin"), "Rscript"),
  library_paths = .libPaths(),
  min_block_tokens = 8L,
  equivalence_levels = character(),
  entrypoints_only = FALSE, cache = NULL, cache_limit = 10000L, jobs = 1L, launch = NULL
) {
  if (
    !is.numeric(timeout) ||
      length(timeout) != 1L ||
      !is.finite(timeout) ||
      timeout <= 0
  ) {
    stop("timeout must be a positive finite number of seconds.", call. = FALSE)
  }
  if (
    !is.character(rscript) ||
      length(rscript) != 1L ||
      is.na(rscript) ||
      !file.exists(rscript)
  ) {
    stop("rscript must name an existing Rscript executable.", call. = FALSE)
  }
  rscript <- normalizePath(rscript, winslash = "/", mustWork = TRUE)
  library_paths <- plan_characters(library_paths, "library_paths")
  if (any(!dir.exists(library_paths))) {
    stop("All library_paths must exist.", call. = FALSE)
  }
  library_paths <- unique(normalizePath(
    library_paths,
    winslash = "/",
    mustWork = TRUE
  ))
  if (!is.null(launch)) launch <- declaration_input(launch, "launch")
  audit <- audit_project(root, include, exclude, max_expansions,
                         cache = cache, cache_limit = cache_limit, jobs = jobs,
                         min_block_tokens = min_block_tokens, equivalence_levels = equivalence_levels,
                         launch = launch)
  paths <- vapply(audit$scripts, `[[`, "", "path")
  order <- plan_characters(order, "order")
  skip <- plan_characters(skip, "skip")
  if (
    anyDuplicated(order) ||
      anyDuplicated(skip) ||
      any(!c(order, skip) %in% paths)
  ) {
    stop(
      "order and skip must name discovered scripts without duplicates.",
      call. = FALSE
    )
  }
  if (
    !is.list(settings) ||
      (length(settings) &&
        (is.null(names(settings)) ||
          anyDuplicated(names(settings)) ||
          any(!names(settings) %in% paths)))
  ) {
    stop("settings must be a named list of discovered scripts.", call. = FALSE)
  }
  if (!is.logical(entrypoints_only) || length(entrypoints_only) != 1L || is.na(entrypoints_only)) {
    stop("entrypoints_only must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.null(launch)) {
    spec <- launch_declaration(launch, audit$root, max_expansions, project_io_rules(audit$root)$rules)
    settings <- launch_plan_settings(spec, settings)
  }
  entrypoints <- paths
  if (entrypoints_only) {
    policy <- project_policy(audit$root)
    entrypoints <- policy$data$entrypoints
    if (!identical(policy$hash, audit$inputs$policy_hash)) {
      stop("Policy changed while planning.", call. = FALSE)
    }
    if (!length(entrypoints) || any(!entrypoints %in% paths)) {
      stop("Policy entrypoints must name discovered scripts.", call. = FALSE)
    }
  }
  selected <- paths[
    paths %in% entrypoints & !paths %in% skip &
      vapply(
        audit$scripts,
        function(x) x$status %in% c("parsed", "parse_error"),
        logical(1)
      )
  ]
  automatic <- dependency_order(audit, selected, settings)
  if (length(order) && !setequal(order, selected)) {
    stop(
      "Explicit order must contain every planned script exactly once.",
      call. = FALSE
    )
  }
  ordered <- if (length(order)) order else automatic$scripts
  runs <- list()
  for (path in c(ordered, setdiff(paths, ordered))) {
    script <- audit$scripts[[match(path, paths)]]
    setting <- settings[[path]] %or% list()
    if (
      !is.list(setting) ||
        (length(setting) &&
          (is.null(names(setting)) || anyDuplicated(names(setting)))) ||
        any(!names(setting) %in% c("working_directory", "args"))
    ) {
      stop(
        "Script settings support only working_directory and args.",
        call. = FALSE
      )
    }
    wd <- plan_working_directory(setting$working_directory %or% ".")
    if (!dir.exists(file.path(audit$root, wd))) {
      stop("Working directory does not exist: ", wd, call. = FALSE)
    }
    args <- plan_characters(setting$args %or% character(), "script args")
    status <- if (path %in% skip || !path %in% entrypoints) {
      "excluded"
    } else if (path %in% selected) {
      "planned"
    } else {
      "unavailable"
    }
    runs[[length(runs) + 1L]] <- list(
      id = sprintf("run-%04d", length(runs) + 1L),
      script = path,
      source_md5 = script$md5,
      status = status,
      reason = if (status == "excluded") {
        if (path %in% skip) "user_requested" else "not_an_entrypoint"
      } else if (status == "unavailable") {
        script$status
      } else {
        NULL
      },
      working_directory = wd,
      args = as.list(args),
      timeout_seconds = timeout
    )
  }
  list(
    schema_version = .astr_plan_schema,
    type = "execution_plan",
    audit = audit,
    execution = list(
      rscript = rscript,
      library_paths = as.list(library_paths),
      startup_flags = list("--vanilla"),
      launcher = "Rscript_source_expressions",
      environment = "inherited_values_not_recorded",
      stdin = "closed",
      protection = runtime_plan_protection(),
      network = "denied",
      initial_state = "fresh_copy_with_existing_files",
      retry = "none"
    ),
    ordering = list(
      method = if (length(order)) {
        "explicit"
      } else {
        "unique_top_level_dependencies"
      },
      used_dependency_ids = if (length(order)) list() else automatic$used,
      ignored_dependencies = automatic$ignored,
      cycle_groups = automatic$cycles,
      limitations = list(
        "Only unconditional top-level operations with one path, one producer and the configured root as initial working directory constrain automatic order.",
        "Source references alone do not impose producer order; nested source execution is observed separately.",
        "Ordering is deterministic, not proof of intended execution order."
      )
    ),
    runs = runs
  )
}

validate_execution_plan <- function(plan) {
  if (
    !is.list(plan) ||
      !identical(plan$schema_version, .astr_plan_schema) ||
      !identical(plan$type, "execution_plan") ||
      length(plan$audit$schema_version) != 1L ||
      !plan$audit$schema_version %in% c("0.4.2", .astr_audit_schema) ||
      !identical(plan$audit$mode, "static") ||
      !identical(plan$audit$tool$version, .astr_version)
  ) {
    stop(
      "Expected an astr 0.4.2 execution plan from this tool version.",
      call. = FALSE
    )
  }
  if (
    length(plan$execution$protection) != 1L ||
      !plan$execution$protection %in% c("macos_write_restricted", "linux_bubblewrap") ||
      !identical(plan$execution$network, "denied") ||
      !identical(plan$execution$startup_flags, list("--vanilla")) ||
      !identical(plan$execution$launcher, "Rscript_source_expressions") ||
      !identical(plan$execution$stdin, "closed") ||
      !identical(plan$execution$environment, "inherited_values_not_recorded") ||
      !identical(
        plan$execution$initial_state,
        "fresh_copy_with_existing_files"
      ) ||
      !identical(plan$execution$retry, "none")
  ) {
    stop(
      "Unsupported execution or protection settings; create a new plan.",
      call. = FALSE
    )
  }
  plan_characters(plan$execution$library_paths, "library paths")
  relative_spec(
    plan_characters(plan$audit$configuration$exclude, "copy exclusions"),
    "copy exclusions"
  )
  if (!is.list(plan$runs)) {
    stop("Plan runs must be a list.", call. = FALSE)
  }
  paths <- vapply(plan$runs, `[[`, "", "script")
  ids <- vapply(plan$runs, `[[`, "", "id")
  if (
    anyDuplicated(paths) ||
      anyDuplicated(ids) ||
      any(!grepl("^run-[0-9]+$", ids))
  ) {
    stop("Plan run identifiers and scripts must be unique.", call. = FALSE)
  }
  relative_spec(paths, "planned scripts")
  if (!setequal(paths, vapply(plan$audit$scripts, `[[`, "", "path"))) {
    stop("Plan targets differ from the static inventory.", call. = FALSE)
  }
  for (run in plan$runs) {
    if (
      !run$status %in% c("planned", "excluded", "unavailable") ||
        !is.numeric(run$timeout_seconds) ||
        length(run$timeout_seconds) != 1L ||
        !is.finite(run$timeout_seconds) ||
        run$timeout_seconds <= 0
    ) {
      stop("Invalid run status or timeout in plan.", call. = FALSE)
    }
    plan_working_directory(run$working_directory)
    plan_characters(run$args, "run arguments")
    if (run$status == "planned") {
      source <- Filter(function(x) x$path == run$script, plan$audit$scripts)[[
        1L
      ]]
      if (
        !is.character(run$source_md5) ||
          length(run$source_md5) != 1L ||
          is.na(run$source_md5) ||
          !identical(run$source_md5, source$md5)
      ) {
        stop("Planned source checksum is inconsistent.", call. = FALSE)
      }
    }
  }
  invisible(plan)
}

#' Save an Execution Plan as JSON
#'
#' @description
#' Validates and serializes the plan without executing target code.
#'
#' @param plan An execution plan returned by \code{plan_audit()}.
#'
#' @param file Output path, or \code{""} for standard output. Parent directories are created and existing output files are replaced.
#'
#' @returns
#' The plan, invisibly.
#'
#' @seealso
#' \code{plan_audit()}, \code{run_audit()}
#'
#' @export
write_plan <- function(plan, file = "") {
  validate_execution_plan(plan)
  write_json_document(plan, file)
  invisible(plan)
}
