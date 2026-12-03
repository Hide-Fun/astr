summarize_symbol_evidence <- function(symbols) {
  duplicated_definitions <- shadowed <- multiple_assignments <- list()
  guarded <- character()
  uncertain_chains <- list()
  links <- symbols$index$source_links
  targets <- split(links, vapply(links, `[[`, "", "script"))
  for (chain in symbols$chains) {
    by_name <- split(chain$bindings, vapply(chain$bindings, `[[`, "", "name"))
    for (name in names(by_name)) {
      entries <- by_name[[name]]
      if (any(vapply(entries, `[[`, FALSE, "guarded"))) guarded <- c(guarded, name)
      segments <- split(entries, vapply(entries, `[[`, 1L, "segment"))
      for (segment in segments) {
        certain <- Filter(function(x) !x$guarded, segment)
        defined <- unique(unlist(lapply(certain, `[[`, "definition"), use.names = FALSE))
        if (length(defined) > 1L) {
          duplicated_definitions[[name]] <- unique(c(duplicated_definitions[[name]], defined))
        }
        writers <- unique(vapply(certain, `[[`, "", "script"))
        if (length(writers) > 1L) {
          multiple_assignments[[name]] <- unique(c(
            multiple_assignments[[name]], vapply(certain, `[[`, "", "key")
          ))
        }
        previous <- NULL
        for (entry in segment) {
          if (!is.null(previous$definition) && !is.null(entry$definition) &&
              !identical(previous$definition, entry$definition) && entry$sourced &&
              !previous$guarded && !entry$guarded) {
            shadowed[[name]] <- unique(c(shadowed[[name]], previous$definition, entry$definition))
          }
          previous <- entry
        }
      }
    }
    if (!length(chain$reasons)) next
    pending <- unlist(chain$scripts, use.names = FALSE)
    reachable <- character()
    unresolved_target <- FALSE
    while (length(pending)) {
      current <- pending[[1L]]
      pending <- pending[-1L]
      if (current %in% reachable) next
      reachable <- c(reachable, current)
      for (link in targets[[current]]) {
        if (is.null(link$target)) unresolved_target <- TRUE
        pending <- c(pending, link$target)
      }
    }
    unknown_scope <- unresolved_target ||
      any(chain$reasons %in% c("dynamic_environment", "expansion_limit"))
    uncertain_chains[[length(uncertain_chains) + 1L]] <- list(
      scripts = reachable, unknown_scope = unknown_scope,
      expansion_limit = "expansion_limit" %in% chain$reasons
    )
  }
  list(
    duplicate = duplicated_definitions,
    shadowed = shadowed,
    multiple = multiple_assignments,
    guarded = sort_keys(guarded),
    uncertain_chains = uncertain_chains
  )
}

build_symbol_findings <- function(symbols, definitions) {
  findings <- evaluations <- list()
  binding_index <- symbols$index$bindings
  evidence <- summarize_symbol_evidence(symbols)
  resolved <- Filter(function(ref) length(ref$definitions) == 1L, symbols$index$references)
  referenced <- sort_keys(unlist(lapply(resolved, `[[`, "definitions"), use.names = FALSE))
  unknown_references <- any(vapply(symbols$index$references, function(ref) {
    ref$kind == "unknown_reference"
  }, logical(1)))
  uncertain_names <- sort_keys(vapply(Filter(function(ref) {
    !is.null(ref$name) && length(ref$definitions) != 1L
  }, symbols$index$references), `[[`, "", "name"))
  dynamic_scripts <- vapply(symbols$index$uncertainty, `[[`, "", "script")
  incomplete_sources <- any(vapply(symbols$index$source_links, function(link) {
    !is.null(link$reason)
  }, logical(1)))
  record <- function(code, message, severity, verdict, defs = list(), binds = list()) {
    definition_keys <- sort_keys(vapply(defs, `[[`, "", "key"))
    binding_keys <- sort_keys(vapply(binds, `[[`, "", "key"))
    scripts <- sort_keys(c(vapply(defs, `[[`, "", "script"), vapply(binds, `[[`, "", "script")))
    key <- finding_key(code, c(definition_keys, binding_keys))
    evaluations[[length(evaluations) + 1L]] <<- c(list(code = code, key = key), verdict)
    if (verdict$determination != "not_holds") {
      findings[[length(findings) + 1L]] <<- c(list(
        id = paste0("symbol-finding:", length(findings) + 1L), key = key, code = code,
        message = message, severity = severity, scripts = as.list(scripts),
        io_ids = list(), access_ids = list(), file_ids = list(),
        dependency_ids = list(), cycle_ids = list(),
        definition_keys = as.list(definition_keys), binding_keys = as.list(binding_keys)
      ), verdict)
    }
  }
  uncertain_order <- function(paths, name) {
    relevant <- Filter(function(chain) {
      count <- sum(paths %in% chain$scripts)
      count > 1L || (count > 0L && chain$unknown_scope)
    }, evidence$uncertain_chains)
    if (length(relevant) || name %in% evidence$guarded) {
      expansion <- any(vapply(relevant, `[[`, FALSE, "expansion_limit"))
      return(audit_determination(
        "undetermined", if (expansion) "expansion_limit" else "order_undetermined",
        if (expansion) "source_chain_expansion_limit" else "symbol_visibility_unresolved",
        "/symbols/source_chains"
      ))
    }
    NULL
  }
  verdict_for <- function(holds, uncertain = NULL) {
    if (holds) audit_determination("holds") else uncertain %or% audit_determination("not_holds")
  }
  named <- Filter(function(x) !is.null(x$name), definitions)
  by_name <- split(named, vapply(named, `[[`, "", "name"))
  local <- Filter(function(x) !is.null(x$scope) && !is.null(x$definition), binding_index)
  for (name in sort_keys(names(by_name))) {
    defs <- by_name[[name]]
    if (length(defs) < 2L) next
    paths <- vapply(defs, `[[`, "", "script")
    local_defs <- Filter(function(x) identical(x$name, name) && !x$guarded, local)
    local_groups <- split(local_defs, vapply(local_defs, `[[`, "", "scope"))
    local_duplicates <- unlist(lapply(local_groups, function(x) {
      keys <- unique(vapply(x, `[[`, "", "definition"))
      if (length(keys) > 1L) keys
    }), use.names = FALSE)
    duplicates <- c(local_duplicates, evidence$duplicate[[name]])
    duplicate <- length(duplicates) > 0L
    uncertain <- uncertain_order(paths, name)
    if (is.null(uncertain) && any(vapply(local, function(x) {
      identical(x$name, name) && x$guarded
    }, logical(1)))) {
      uncertain <- audit_determination(
        "undetermined", "order_undetermined", "conditional_binding", "/symbols/bindings"
      )
    }
    witnesses <- function(keys) {
      if (length(keys)) Filter(function(x) x$key %in% keys, defs) else defs
    }
    record("duplicate_definition", "Several definitions share a visible binding.",
      "warning", verdict_for(duplicate, uncertain), witnesses(duplicates)
    )
    separate <- if (duplicate) audit_determination("not_holds") else verdict_for(is.null(uncertain), uncertain)
    record("same_name_definitions", "Definitions with this name occupy separate visible scopes.",
      "info", separate, defs
    )
    replaced <- evidence$shadowed[[name]]
    record("shadowed_by_source", "A later source call replaces an earlier function definition.",
      "warning", verdict_for(length(replaced) > 0L, uncertain), witnesses(replaced)
    )
  }

  global <- Filter(function(x) is.null(x$scope), binding_index)
  global_by_name <- split(global, vapply(global, `[[`, "", "name"))
  for (name in sort_keys(names(global_by_name))) {
    binds <- global_by_name[[name]]
    paths <- sort_keys(vapply(binds, `[[`, "", "script"))
    if (length(paths) < 2L) next
    witnesses <- evidence$multiple[[name]]
    record("global_multiple_assignment", "Several scripts bind the same global name in a source chain.",
      "warning", verdict_for(length(witnesses) > 0L, uncertain_order(paths, name)),
      binds = if (length(witnesses)) Filter(function(x) x$key %in% witnesses, binds) else binds
    )
  }

  for (definition in named) {
    determined_reference <- definition$key %in% referenced
    uncertain <- NULL
    if (!determined_reference &&
        (unknown_references || definition$name %in% uncertain_names || incomplete_sources ||
          length(dynamic_scripts))) {
      uncertain <- audit_determination(
        "undetermined", "unknown_call", "reference_target_unresolved", "/symbols/references"
      )
    }
    verdict <- if (determined_reference) {
      audit_determination("not_holds")
    } else {
      verdict_for(is.null(uncertain), uncertain)
    }
    record("unreferenced_definition", "No reference to this definition was resolved in the analyzed files.",
      "info", verdict, list(definition)
    )
  }
  list(findings = findings, evaluations = evaluations)
}
