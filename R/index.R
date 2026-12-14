#' Save a static comparison point for incremental audits
#'
#' @inheritParams audit_project
#' @param index_dir Directory for the comparison point and optional working
#'   changes. Must be under \code{.astr} or outside the project.
#' @details
#' This is the only operation that advances the index comparison point.
#' Source discovery includes the same untracked and archived files as
#' \code{audit_project()}. No target code is run. The comparison point is
#' separate from a reviewed baseline and from the disposable summary cache.
#' @returns A small index receipt, including counts and the snapshot digest.
#' @seealso \code{check_audit()}, \code{context_audit()}
#' @export
index_audit <- function(
  root = ".", index_dir = file.path(root, ".astr", "index"),
  include = character(), exclude = character(), max_expansions = 100L,
  cache = file.path(root, ".astr", "cache"), cache_limit = 10000L, jobs = 1L,
  min_block_tokens = 8L, equivalence_levels = character(), launch = NULL
) {
  session <- static_session(root, include, exclude, max_expansions, cache, cache_limit, jobs,
                            min_block_tokens, equivalence_levels, launch)
  directory <- index_directory(session$root, index_dir)
  session$indexing <- TRUE
  facts <- static_facts(session)
  links <- index_labels(session, facts)
  snapshot <- index_projection(session, facts, links)
  digest <- write_index(directory, "base", snapshot)
  records <- index_flatten(snapshot$parts, "io")
  list(
    schema_version = .astr_agent_schema, type = "audit_index", status = "completed",
    root = session$root, snapshot = digest, target_code_executed = FALSE,
    scripts = length(snapshot$parts), io = length(records), paths = length(snapshot$probes),
    unresolved_io = sum(vapply(records, function(x) x$unresolved, logical(1))),
    warnings = length(snapshot$warnings), inputs = audit_comparison_inputs(session)
  )
}

index_refresh <- function(session, previous, dirty, full) {
  session$indexing <- TRUE
  if (full) {
    facts <- static_facts(session)
    links <- index_labels(session, facts)
    return(list(snapshot = index_projection(session, facts, links, warnings_only = FALSE), facts = facts,
                selected = sort_keys(c(names(previous$parts), names(links$labels))), mode = "full"))
  }
  if (!length(dirty)) {
    return(list(snapshot = previous, selected = character(), mode = "reused"))
  }
  # Start with old neighbours so lost readers, deleted source files and
  # split cycles survive removal of an edge. A changed script can introduce
  # new path aliases, wrappers or symbol bindings. Expand until no previous
  # component touches any of the newly resolved facts.
  selected <- index_closure(previous, dirty)
  # The joins can change as the scope grows. File-local summaries do not.
  prepared <- new.env(parent = emptyenv())
  repeat {
    facts <- static_facts(session, selected, prepared)
    links <- index_labels(session, facts)
    discovered <- c(names(links$labels),
                    index_neighbours(previous$reverse, index_strings(links$labels)))
    if (all(discovered %in% selected)) break
    selected <- index_closure(previous, c(selected, discovered))
  }
  if (!is.null(session$cache_config)) prune_summary_cache(session$cache_config)
  update <- index_projection(session, facts, links)
  list(snapshot = index_merge(previous, update, selected), facts = facts,
       selected = selected, mode = "incremental")
}

# Cache the working delta relative to the fixed base. Its absence, corruption,
# or a different base only costs work. It cannot suppress a new finding.
index_overlay <- function(snapshot, selected, checksum) {
  parts <- snapshot$parts[intersect(selected, names(snapshot$parts))]
  watched <- sort_keys(index_strings(lapply(parts, function(x) x$watch)))
  list(
    base = checksum, selected = as.list(selected), listed = snapshot$listed, parts = parts,
    warnings = Filter(function(w) any(index_strings(w$scripts) %in% selected), snapshot$warnings),
    probes = snapshot$probes[watched]
  )
}

indexed_state <- function(session, directory, full = FALSE) {
  directory <- index_directory(session$root, directory)
  saved <- read_index(directory)
  base <- previous <- saved$data
  if (!identical(base$contract, index_contract(session))) {
    stop("Incompatible index. Use the same root, rules, policy, launch and scan options as 'astr index'.",
         call. = FALSE)
  }
  selected <- character()
  cache <- !is.null(session$cache_config) && !full
  if (cache) {
    overlay <- read_index(directory, "head")$data
    if (identical(overlay$base, saved$checksum)) {
      selected <- index_strings(overlay$selected)
      if (length(selected)) previous <- index_merge(base, overlay, selected)
    }
  }
  dirty <- if (!full) index_dirty(session, previous)
  refresh <- index_refresh(session, previous, dirty, full)
  current <- refresh$snapshot
  diff <- if (refresh$mode == "reused" && !length(selected)) {
    list(scripts = character(), paths = character())
  } else index_delta(base, current)
  if (cache && length(dirty)) {
    # A file may have pointed to many different outputs during editing.
    # Do not keep rewriting components that have returned to the base.
    replaced <- index_affected(base, current, diff$scripts, diff$paths)
    if (length(selected) || length(replaced)) {
      write_index(directory, "head", index_overlay(current, replaced, saved$checksum))
    }
  }
  metadata <- audit_meta(session, refresh$facts %or% list(cache_records = list()))
  metadata$nondeterministic$index <- list(
    mode = refresh$mode, recomputed = as.list(refresh$selected)
  )
  list(base = base, head = current, snapshot = saved$checksum, meta = metadata,
       changes = index_changes(diff, session$root))
}
