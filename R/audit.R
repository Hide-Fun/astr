.astr_version <- "0.0.10"
.astr_audit_schema <- "0.5.0"
.astr_key_version <- 2L
.astr_rule_version <- "8"
.astr_plan_schema <- "0.4.2"
.astr_event_schema <- "0.4.2"

#' Inspect File Input and Output Candidates Without Running Code
#'
#' @description
#' Lists R scripts, parses them with source locations, and extracts known file calls
#' with bounded path expressions. Builds static dependency candidates and findings.
#' Never executes inspected code or loads target packages.
#'
#' @param root Existing project directory. Relative file arguments in inspected code are tentatively anchored here.
#'
#' @param include Additional root-relative script paths, including files without an R extension.
#'
#' @param exclude Root-relative files or directory prefixes to exclude. No glob matching is performed.
#'
#' @param cache Optional directory for file summaries, outside the project or
#'   under an excluded directory.
#' @param cache_limit Maximum number of saved file summaries.
#' @param jobs Maximum number of workers preparing file summaries.
#' @param min_block_tokens Minimum number of tokens for a top-level expression
#'   to participate in structural equivalence.
#' @param equivalence_levels Requested structural comparison levels: L0, L1 or L2.
#'   Policy-forbidden levels are always included.
#' @param launch Optional local JSON path or named list of static launch
#'   declarations. Only scripts named in its settings receive these assumptions.
#' @param max_expansions Integer from 1 to 10000. Bounds alternative states, candidate counts, vector sizes, evaluation steps per expression, and the total unrolled loop states per source file. Expression depth is bounded by the smaller of this value and 50. String computations also use a conservative 1 MiB bound.
#'
#' @details
#' Discovery includes hidden and archived files with extensions \code{.R} and
#' \code{.r}, independently of Git ignore rules. Git metadata, \code{.worktree}
#' and \code{.worktrees} at any depth, and the root \code{.astr} directory are
#' excluded and reported. These exclusions also apply to execution planning and
#' workspace copying. Directory symlinks are not
#' followed. Fixed, in-root source references can add extensionless scripts.
#'
#' Tracks simple assignments, supported base string functions, correlated branches,
#' finite for loops, and local path helpers consisting of pure supported expressions.
#' Unknown calls invalidate base flow values and the working directory. A separate
#' bounded pass for Rscript entries infers absolute paths from calls, assuming
#' unknown calls do not secretly mutate retained bindings. Eligible top-level
#' literal source calls propagate bindings when the evaluation environment and final state
#' are known. Supported native and magrittr pipelines propagate path arguments.
#' Unsupported pipeline forms, replacement
#' assignments, while/repeat loops, partial argument matching, and omitted path
#' arguments remain unresolved. Function bindings are checked conservatively across
#' the whole file. Unqualified known calls otherwise assume standard bindings.
#' Paths anchored to the root are assumptions, not canonical file identities or
#' evidence of execution. UTF-8 source text is expected. Parsing failures remain
#' in the report. Candidate paths and unresolved alternatives are both retained.
#'
#' Dependencies retain every contributing writer and distinguish producer candidates,
#' existing external inputs, missing inputs, and unknown input states. Existing
#' realpaths and prospective paths below existing ancestors are matched separately
#' from unresolved identities. Hard links and case aliases of missing paths are not
#' unified. Graph metadata is sampled after static analysis, separately from the
#' initial inventory. No target files or directories are created.
#'
#' Only potential accesses contribute to dependency findings; inactive, deferred,
#' and quoted accesses remain in the graph with reasons. Cycles use inter-script
#' read/write dependencies and source references. Local read/write updates are
#' reported separately. Repeated visits to one source location are not counted as
#' multiple writers. Findings are candidates, not observations of execution,
#' overwrites, file versions, or past provenance.
#'
#' @returns
#' A list with schema version, configuration, file inventory, script statuses, stable identities, function definitions, a symbol index, derived I/O rules, input fingerprints,
#' input/output candidates, diagnostics, dependency graph, findings, evaluations, coverage
#' limitations, and summary counts.
#' The status \code{completed} describes report production, not analysis completeness.
#' The schema is distributed at \code{system.file("schema", "audit.schema.json", package = "astr")}.
#'
#' @examples
#' root <- tempfile("astr-example-")
#' dir.create(root)
#' writeLines('saveRDS(model, "fit.rds")', file.path(root, "fit.R"))
#' report <- audit_project(root)
#' report$io[[1]]$path$literal
#' unlink(root, recursive = TRUE)
#'
#' @export
audit_project <- function(
  root = ".",
  include = character(),
  exclude = character(),
  max_expansions = 100L,
  cache = NULL,
  cache_limit = 10000L,
  jobs = 1L,
  min_block_tokens = 8L,
  equivalence_levels = character(), launch = NULL
) {
  session <- static_session(root, include, exclude, max_expansions, cache, cache_limit, jobs,
                            min_block_tokens, equivalence_levels, launch)
  assemble_audit(session, static_facts(session))
}

static_session <- function(
  root = ".",
  include = character(),
  exclude = character(),
  max_expansions = 100L,
  cache = NULL,
  cache_limit = 10000L,
  jobs = 1L,
  min_block_tokens = 8L,
  equivalence_levels = character(), launch = NULL
) {
  if (
    !is.character(root) ||
      length(root) != 1L ||
      is.na(root) ||
      !dir.exists(root)
  ) {
    stop("root must be an existing directory.", call. = FALSE)
  }
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  if (
    !is.numeric(max_expansions) ||
      length(max_expansions) != 1L ||
      is.na(max_expansions) ||
      !is.finite(max_expansions) ||
      max_expansions < 1 ||
      max_expansions > 10000 ||
      max_expansions != floor(max_expansions)
  ) {
    stop(
      "max_expansions must be an integer between 1 and 10000.",
      call. = FALSE
    )
  }
  max_expansions <- as.integer(max_expansions)
  if (!is.numeric(min_block_tokens) || length(min_block_tokens) != 1L ||
      !is.finite(min_block_tokens) || min_block_tokens < 1 ||
      min_block_tokens > .Machine$integer.max || min_block_tokens != floor(min_block_tokens)) {
    stop("min_block_tokens must be a positive integer.", call. = FALSE)
  }
  min_block_tokens <- as.integer(min_block_tokens)
  include <- relative_spec(include, "include")
  exclude <- relative_spec(unique(c(".astr", exclude)), "exclude")
  parameters <- list(
    include = as.list(include), exclude = as.list(exclude),
    max_expansions = max_expansions, min_block_tokens = min_block_tokens
  )
  jobs <- summary_jobs(jobs)
  cache_config <- NULL
  inventory <- scan_project(root, include, exclude)
  project_rules <- project_io_rules(root)
  policy <- project_policy(root)
  levels <- equivalence_levels_checked(c(
    equivalence_levels_checked(equivalence_levels),
    unlist(policy$data$forbid_equivalence, use.names = FALSE)
  ))
  parameters$equivalence_levels <- as.list(levels)
  rules <- project_rules$rules
  spec <- launch_declaration(launch, root, max_expansions, rules)
  if (!is.null(spec)) parameters$launch_hash <- spec$hash
  rule_index <- index_io_rules(rules)
  rule_inputs <- if (length(project_rules$explicit)) {
    list(rules = rules, explicit = as.list(project_rules$explicit))
  } else rules
  rules_hash <- astr_hash(key_components(.astr_rule_version, rule_inputs))[[1L]]
  if (!is.null(cache)) {
    if (!is.character(cache) || length(cache) != 1L || is.na(cache) || !nzchar(cache)) {
      stop("cache must be a directory path.", call. = FALSE)
    }
    if (!is.numeric(cache_limit) || length(cache_limit) != 1L || !is.finite(cache_limit) ||
        cache_limit < 1L || cache_limit > .Machine$integer.max || cache_limit != floor(cache_limit)) {
      stop("cache_limit must be a positive integer.", call. = FALSE)
    }
    physical <- inspect_graph_path(if (grepl("^/|^[A-Za-z]:", cache)) {
      cache
    } else {
      file.path(getwd(), cache)
    }, root)
    if (physical$identity == "unresolved") {
      stop("The cache directory could not be resolved.", call. = FALSE)
    }
    cache <- physical$match_path
    if (is_within(cache, root)) {
      relative_cache <- substring(cache, nchar(root) + 2L)
      ignored <- if (nzchar(relative_cache)) excluded_by(relative_cache, exclude)
      if (is.null(ignored) ||
          (!identical(ignored, ".astr") && !dir.exists(file.path(root, ignored)))) {
        stop("Place the cache outside the project, in .astr, or under an existing excluded directory.",
          call. = FALSE
        )
      }
    }
    cache_config <- new_summary_cache(cache, as.integer(cache_limit), rules_hash, list(
      max_expansions = max_expansions, equivalence_levels = as.list(levels),
      root = root, launch = if (!is.null(spec)) list(root = root, hash = spec$hash)
    ))
  }
  inputs <- list(
    astr_version = .astr_version,
    schema_version = .astr_audit_schema,
    key_version = .astr_key_version,
    r_version = as.character(getRversion()),
    os = unname(Sys.info()[["sysname"]]),
    hash_algorithm = "md5",
    rules_hash = rules_hash,
    policy_hash = policy$hash,
    parameters = parameters,
    sources = list()
  )
  list(
    root = root, include = include, exclude = exclude, inventory = inventory,
    inputs = inputs, parameters = parameters, rule_index = rule_index,
    project_rules = project_rules, policy = policy, spec = spec, levels = levels,
    cache = cache, cache_config = cache_config, jobs = jobs
  )
}

# Selection is internal to incremental checks. Public scans always start
# from the entire inventory, including untracked and archived scripts.
static_facts <- function(session, selected = NULL, prepared = NULL) {
  root <- session$root
  inventory <- session$inventory
  rule_index <- session$rule_index
  max_expansions <- session$parameters$max_expansions
  cache_config <- session$cache_config
  spec <- session$spec
  levels <- session$levels
  jobs <- session$jobs
  exclude <- session$exclude
  cache_records <- list()
  listed <- sort(unique(inventory$scripts), method = "radix")
  pending <- if (is.null(selected)) listed else intersect(listed, selected)
  scripts <- summaries <- list()
  io <- definitions <- list()
  diagnostics <- inventory$diagnostics
  seen <- character()
  expanding <- !is.null(prepared)
  if (!expanding) prepared <- new.env(parent = emptyenv())
  worker_args <- list(root = root, rule_index = rule_index, limit = max_expansions,
                      cache = cache_config, levels = levels, spec = spec)
  worker <- do.call(make_summary_worker, worker_args, quote = TRUE)
  cluster <- NULL
  tasks <- if (jobs > 1L) setdiff(pending, ls(prepared, all.names = TRUE))
  if (length(tasks) > 1L) {
    if (.Platform$OS.type == "windows") {
      cluster <- parallel::makePSOCKcluster(min(jobs, length(tasks)), rscript_args = "--vanilla")
      on.exit(parallel::stopCluster(cluster), add = TRUE)
      entries <- parallel::parLapply(cluster, tasks, worker)
    } else if (isNamespaceLoaded("processx")) {
      entries <- isolated_summaries(tasks, min(jobs, length(tasks)), worker_args)
    } else {
      entries <- parallel::mclapply(tasks, worker, mc.cores = min(jobs, length(tasks)))
    }
    for (i in seq_along(entries)) {
      entry <- entries[[i]]
      if (!is.list(entry) || is.null(entry$summary)) {
        stop("File summary worker failed: ", tasks[[i]], call. = FALSE)
      }
      assign(tasks[[i]], entry, prepared)
    }
  }
  while (length(pending)) {
    relative <- pending[[1L]]
    pending <- pending[-1L]
    if (relative %in% seen) {
      next
    }
    seen <- c(seen, relative)
    entry <- get0(relative, prepared, inherits = FALSE)
    if (is.null(entry)) {
      entry <- worker(relative)
      if (expanding) assign(relative, entry, prepared)
    } else if (!expanding) {
      rm(list = relative, envir = prepared)
    }
    if (!is.null(cache_config)) {
      cache_records[[length(cache_records) + 1L]] <- list(path = relative, status = entry$cache_status)
    }
    summaries[[relative]] <- entry$summary
    parsed <- materialize_script(entry$summary, root)
    scripts[[length(scripts) + 1L]] <- parsed$script
    io <- c(io, parsed$io)
    definitions <- c(definitions, parsed$definitions)
    diagnostics <- c(diagnostics, parsed$diagnostics)
    literal_sources <- Filter(function(site) {
      !site$guarded && source_uses_project_environment(site$node)
    }, program_sources(parsed$program))
    extra_sources <- lapply(literal_sources, function(site) literal_source_path(site$node, root))
    names(extra_sources) <- vapply(literal_sources, function(site) site$node$io_id, "")
    for (record in parsed$io) {
      if (record$resource != "code" || "quoted" %in% unlist(record$context)) {
        next
      }
      references <- unique(unlist(lapply(
        record$path$candidates,
        `[[`,
        "anchored_path"
      )))
      extra <- extra_sources[[record$id]]
      if (!is.null(extra) && file.exists(extra)) references <- unique(c(references, extra))
      for (reference in references) {
        if (!file.exists(reference)) {
          diagnostics[[length(diagnostics) + 1L]] <- diagnostic(
            "source_not_available",
            relative,
            "Referenced source does not currently exist.",
            record$location,
            record$call
          )
          next
        }
        physical <- normalizePath(reference, winslash = "/", mustWork = TRUE)
        if (!is_within(physical, root) || dir.exists(physical)) {
          diagnostics[[length(diagnostics) + 1L]] <- diagnostic(
            "source_not_followed",
            relative,
            "Referenced source is outside the root or is not a file.",
            record$location,
            record$call
          )
          next
        }
        target <- substring(physical, nchar(root) + 2L)
        if (!is.null(excluded_by(target, exclude))) {
          diagnostics[[length(diagnostics) + 1L]] <- diagnostic(
            "source_excluded",
            relative,
            "Referenced source is excluded by the scan configuration.",
            record$location,
            record$call
          )
        } else {
          pending <- sort(unique(c(pending, target)), method = "radix")
        }
      }
    }
  }
  required <- names(spec$profiles)
  if (!is.null(selected)) required <- intersect(required, selected)
  if (length(setdiff(required, seen))) {
    stop("A launch script was not discovered in the audit scope.", call. = FALSE)
  }
  if (length(scripts)) {
    scripts <- scripts[order(
      vapply(scripts, `[[`, "", "path"),
      method = "radix"
    )]
  }
  project_rules <- session$project_rules
  rules <- project_rules$rules
  io <- finalize_static_identities(io)
  symbols <- join_script_symbols(summaries, scripts, root, max_expansions)
  derived <- derive_io_rules(summaries, definitions, io, symbols$index, max_expansions)
  joined <- join_source_values(
    summaries, symbols$index$source_links, io, c(diagnostics, derived$diagnostics),
    c(rules, spec$wrappers), root, max_expansions, derived$sites,
    c(project_rules$explicit, names(spec$wrappers))
  )
  inferred <- cached_inference(summaries, symbols$index$source_links, joined$io, session)
  if (!is.null(cache_config) && !expanding) prune_summary_cache(cache_config)
  io <- classify_unresolved(inferred$io, summaries, inferred$report)
  diagnostics <- joined$diagnostics
  symbol_results <- build_symbol_findings(symbols, definitions)
  equivalence <- join_equivalence(summaries, session$parameters$min_block_tokens,
                                  session$policy$data$forbid_equivalence, levels)
  list(
    scripts = scripts, definitions = definitions, io = io, diagnostics = diagnostics,
    inference = inferred$report, symbols = symbols$index, derived_rules = derived$rules,
    equivalence = equivalence[c("classes", "excluded")],
    findings = c(symbol_results$findings, joined$findings, equivalence$findings),
    evaluations = c(symbol_results$evaluations, joined$evaluations, equivalence$evaluations),
    summaries = if (!is.null(selected) || isTRUE(session$indexing)) summaries,
    cache_records = cache_records
  )
}

audit_meta <- function(session, facts) {
  jobs <- session$jobs
  cache_config <- session$cache_config
  cache_records <- facts$cache_records
  list(nondeterministic = c(
      list(jobs = jobs),
      if (!is.null(cache_config)) {
        list(cache = list(directory = session$cache, limit = session$cache_config$limit, scripts = cache_records))
      }
    ))
}

assemble_audit <- function(session, facts, traversal = TRUE) {
  root <- session$root
  policy <- session$policy
  inventory <- session$inventory
  scripts <- facts$scripts
  definitions <- facts$definitions
  diagnostics <- facts$diagnostics
  io <- facts$io
  inputs <- session$inputs
  inputs$sources <- lapply(scripts, function(script) script[c("key", "md5")])
  relationships <- build_dependency_graph(io, scripts, root, policy$data, diagnostics)
  findings <- c(relationships$findings, facts$findings)
  evaluations <- c(relationships$evaluations, facts$evaluations)
  evaluations <- evaluations[order(
    enc2utf8(vapply(evaluations, `[[`, "", "key")), method = "radix"
  )]
  traversal_input <- list(scripts = scripts, definitions = definitions, io = io,
                          symbols = facts$symbols, graph = relationships$graph)
  traversal <- if (traversal) {
    build_traversal_index(traversal_input, context_owner_index(traversal_input))
  }
  list(
    schema_version = .astr_audit_schema,
    inputs = inputs,
    meta = audit_meta(session, facts),
    tool = list(
      name = "astr",
      version = .astr_version,
      rule_version = .astr_rule_version,
      r_version = as.character(getRversion())
    ),
    mode = "static",
    status = "completed",
    root = root,
    configuration = list(
      include = as.list(session$include),
      exclude = as.list(session$exclude),
      working_directory = root,
      encoding = "UTF-8",
      max_expansions = session$parameters$max_expansions,
      min_block_tokens = session$parameters$min_block_tokens
    ),
    files = inventory$files,
    scripts = unname(scripts),
    definitions = definitions,
    equivalence = facts$equivalence,
    symbols = facts$symbols,
    derived_rules = facts$derived_rules,
    exclusions = inventory$exclusions,
    io = io,
    diagnostics = diagnostics,
    graph = relationships$graph,
    traversal = traversal,
    findings = findings,
    evaluations = evaluations,
    coverage = list(
      scope = "static_dependencies",
      target_code_executed = FALSE,
      runtime = "not_requested",
      dependency_graph = "static_candidates",
      limitations = list(
        "Unqualified calls assume standard function bindings unless shadowed in the file.",
        "The base flow invalidates values on unknown calls. Inferred Rscript paths assume no hidden mutation of retained bindings.",
        "Only bounded branches, finite for loops, and pure local path helpers are interpreted.",
        "Bindings are imported only from a top-level literal source with a statically resolved environment and final state.",
        "Unsupported pipe forms, replacement assignments, and while/repeat loops remain unresolved.",
        "Expression steps and loop states are bounded; depth is capped at min(max_expansions, 50), with a conservative 1 MiB string limit.",
        "Function bindings are conservatively checked across the whole source file.",
        "File reads use UTF-8; symbolic links are not traversed by directory discovery.",
        "Graph matching uses existing realpaths or prospective paths below an existing ancestor, not inode identity; hard links and case aliases of missing paths are not unified.",
        "Graph file metadata is sampled during graph construction, separately from the initial inventory; concurrent filesystem changes are not tracked.",
        "Only potential accesses contribute to dependencies; inactive, deferred and quoted accesses remain in the report.",
        "Producer and cycle candidates do not establish execution, branch compatibility, file versions or the origin of an existing file.",
        "No known producer means none among the contributing resolved candidates; unsupported calls and paths may hide additional producers."
      )
    ),
    summary = list(
      scripts = length(scripts),
      scripts_unparsed = sum(vapply(
        scripts,
        function(x) x$status != "parsed",
        logical(1)
      )),
      io_candidates = length(io),
      diagnostics = length(diagnostics),
      graph_files = length(relationships$graph$files),
      dependencies = length(relationships$graph$dependencies),
      cycles = length(relationships$graph$cycles),
      findings = length(findings),
      warning_findings = sum(vapply(
        findings,
        function(x) x$severity == "warning",
        logical(1)
      ))
    )
  )
}

#' Write an Audit as JSON
#'
#' @description
#' Serializes a report with stable array and null representations. Parent
#' directories are created if necessary. No inspected code is executed.
#' Runtime reports retain run-specific paths, PID and timing data under
#' \code{meta.nondeterministic.runtime}.
#'
#' @param audit A result returned by \code{audit_project()}, \code{run_audit()},
#'   \code{index_audit()}, \code{focus_audit()}, or \code{check_audit()}.
#'   A focused context or compact check is written as one line of JSON.
#'
#' @param file Output path, or \code{""} to write JSON to standard output. Existing output files are replaced.
#'
#' @returns
#' The audit result, invisibly.
#'
#' @export
write_audit <- function(audit, file = "") {
  agent <- is.list(audit) && identical(audit$schema_version, .astr_agent_schema) &&
    isTRUE(audit$type %in% c("audit_index", "audit_focus", "indexed_check", "compact_check"))
  if (!is.list(audit) || length(audit$schema_version) != 1L ||
      (!agent && !audit$schema_version %in% c("0.4.2", .astr_audit_schema))) {
    stop(
      "audit must be an astr audit result with a supported schema version.",
      call. = FALSE
    )
  }
  compact <- agent && audit$type %in% c("audit_focus", "compact_check")
  write_json_document(canonical_runtime_audit(audit), file, pretty = !compact)
  invisible(audit)
}

json_document_text <- function(value, pretty = TRUE) {
  yyjsonr::write_json_str(
    value,
    auto_unbox = TRUE,
    num_specials = "null",
    str_specials = "null",
    pretty = pretty,
    digits = -1L
  )
}

write_json_document <- function(value, file, pretty = TRUE) {
  text <- json_document_text(value, pretty)
  if (identical(file, "")) {
    cat(text, "\n", sep = "")
  } else {
    if (!is.character(file) || length(file) != 1L || is.na(file)) {
      stop("file must be a path.", call. = FALSE)
    }
    directory <- dirname(file)
    if (!dir.exists(directory) && !dir.create(directory, recursive = TRUE)) {
      stop("Could not create the output directory.", call. = FALSE)
    }
    writeLines(text, file, useBytes = TRUE)
  }
  invisible(value)
}
