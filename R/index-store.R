# The base is an explicit comparison point. The head stores only changed
# components, can be discarded, and never advances the comparison point.
.astr_index_version <- 4L
.astr_agent_schema <- "1.0.0"

index_directory <- function(root, directory) {
  if (!is.character(directory) || length(directory) != 1L || is.na(directory) || !nzchar(directory)) {
    stop("Specify a local index directory.", call. = FALSE)
  }
  if (!grepl("^/|^[A-Za-z]:", directory)) directory <- file.path(getwd(), directory)
  physical <- inspect_graph_path(directory, root)
  if (physical$identity == "unresolved" || isTRUE(physical$state$type == "file")) {
    stop("Could not resolve the index directory.", call. = FALSE)
  }
  path <- physical$match_path
  if (is_within(path, root) && !is_within(path, file.path(root, ".astr"))) {
    stop("Place the index under .astr or outside the project.", call. = FALSE)
  }
  if (is_within(directory, root) && !is_within(path, root)) {
    stop("The index directory cannot follow a project link outside the project.", call. = FALSE)
  }
  path
}

index_file <- function(directory, name) {
  file <- file.path(directory, paste0(name, ".jsonl"))
  link <- Sys.readlink(file)
  if ((!is.na(link) && nzchar(link)) || dir.exists(file)) {
    stop("Invalid index file. Do not use symbolic links for index files.", call. = FALSE)
  }
  file
}

# The first line protects the exact bytes of the second, independently of
# simplifications made by the JSON decoder. Never deserialize project code.
write_index <- function(directory, name, data) {
  if (!dir.exists(directory) && !dir.create(directory, recursive = TRUE, mode = "0700")) {
    stop("Could not create the index directory.", call. = FALSE)
  }
  file <- index_file(directory, name)
  payload <- paste0(json_document_text(data, pretty = FALSE), "\n")
  checksum <- astr_hash(payload)[[1L]]
  header <- list(version = .astr_index_version, md5 = checksum)
  temporary <- tempfile(".astr-index-", tmpdir = directory)
  on.exit(unlink(temporary), add = TRUE)
  contents <- paste0(json_document_text(header, pretty = FALSE), "\n", payload)
  writeBin(charToRaw(enc2utf8(contents)), temporary)
  if (!file.rename(temporary, file)) stop("Could not publish the index.", call. = FALSE)
  checksum
}

read_index <- function(directory, name = "base") {
  file <- index_file(directory, name)
  if (!file.exists(file)) {
    if (name == "head") return(NULL)
    stop("Missing comparison index. Run 'astr index ROOT' before editing.", call. = FALSE)
  }
  result <- tryCatch({
    connection <- base::file(file, "rb")
    on.exit(close(connection), add = TRUE)
    header <- jsonlite::parse_json(readLines(connection, n = 1L, warn = FALSE))
    bytes <- readBin(connection, "raw", n = file.size(file))
    stopifnot(identical(header$version, .astr_index_version),
              identical(header$md5, astr_hash(list(bytes))[[1L]]))
    payload <- rawToChar(bytes)
    Encoding(payload) <- "UTF-8"
    data <- yyjsonr::read_json_str(
      payload, obj_of_arrs_to_df = FALSE, arr_of_objs_to_df = FALSE,
      arr_of_arrs_to_matrix = FALSE
    )
    stopifnot(is.list(data), is.list(data$parts), is.list(data$warnings))
    list(data = data, checksum = header$md5)
  }, error = function(e) NULL)
  if (is.null(result) && name == "base") {
    stop("Damaged or incompatible comparison index. Restore it or explicitly re-index.", call. = FALSE)
  }
  result
}

index_contract <- function(session) {
  # Compare the full conditions, including a changed policy, before using
  # any snapshot. Worker count and cache location have no semantic effect.
  astr_hash(key_components(
    session$root, .astr_version, .astr_summary_version, .astr_rule_version,
    session$inputs
  ))[[1L]]
}

index_strings <- function(x) as.character(unlist(x, use.names = FALSE))

index_flatten <- function(parts, field) {
  unlist(lapply(parts, function(part) part[[field]]), recursive = FALSE, use.names = FALSE) %or% list()
}

index_script_hashes <- function(root, paths) {
  if (!length(paths)) return(character())
  files <- file.path(root, paths)
  link <- Sys.readlink(files)
  normal <- suppressWarnings(normalizePath(files, winslash = "/", mustWork = FALSE))
  ok <- (is.na(link) | !nzchar(link)) & startsWith(normal, paste0(root, "/")) &
    !dir.exists(files) & file.exists(files)
  hashes <- rep(NA_character_, length(paths))
  if (any(ok)) hashes[ok] <- unname(tools::md5sum(files[ok]))
  stats::setNames(hashes, paths)
}

# Recheck physical identities on every request, including missing inputs,
# aliases, changes to ancestors and absolute paths outside the inventory.
# No contents of input datasets are read.
index_probes <- function(paths, root) {
  if (!length(paths)) return(list())
  # Most prospective outputs are ordinary missing leaves under a handful
  # of existing directories. Check the *leaf* for a broken link first,
  # then resolve each parent once. All unusual cases use the graph code.
  missing <- which(!file.exists(paths) & !grepl("/$|(^|/)[.]{1,2}$", paths))
  fast <- rep(NA_character_, length(paths))
  if (length(missing)) {
    links <- suppressWarnings(Sys.readlink(paths[missing]))
    missing <- missing[is.na(links) | !nzchar(links)]
    parents <- dirname(paths[missing])
    distinct <- unique(parents)
    existing <- dir.exists(distinct) & file.access(distinct, 1L) == 0L
    resolved <- vapply(distinct[existing], function(parent) {
      info <- inspect_graph_path(parent, root)
      if (identical(info$state$type, "directory")) info$match_path else NA_character_
    }, "", USE.NAMES = FALSE)
    directories <- resolved[match(parents, distinct[existing])]
    use <- which(!is.na(directories))
    fast[missing[use]] <- file.path(directories[use], basename(paths[missing[use]]))
  }
  cache <- new.env(parent = emptyenv())
  probe <- function(path) {
    if (nchar(path, type = "bytes") > 10000L) return(probe_graph_path(path))
    value <- cache[[path]]
    if (is.null(value)) {
      value <- probe_graph_path(path)
      cache[[path]] <- value
    }
    value
  }
  stats::setNames(lapply(seq_along(paths), function(i) {
    if (!is.na(fast[[i]])) return(list(key = fast[[i]], signature = paste0("missing:", fast[[i]])))
    file <- inspect_graph_path(paths[[i]], root, probe)
    if (file$identity == "prospective_path") {
      return(list(key = file$match_path, signature = paste0("missing:", file$match_path)))
    }
    list(key = file_key(file$match_path, file$identity == "unresolved"),
         signature = key_components(file$identity, file$match_path, file$reason, file$state))
  }), paths)
}

index_reverse <- function(parts) {
  labels <- lapply(parts, function(x) {
    c(index_strings(x$labels),
      index_strings(lapply(names(x$edges), function(kind) {
        index_terms(kind, index_strings(x$edges[[kind]]))
      })))
  })
  keys <- index_strings(labels)
  if (!length(keys)) return(list())
  distinct <- sort_keys(keys)
  groups <- split(rep(names(parts), lengths(labels)), match(keys, distinct))
  stats::setNames(groups, distinct)
}

index_neighbours <- function(reverse, labels) {
  if (!length(labels)) return(character())
  index_strings(reverse[unique(labels)])
}

index_closure <- function(snapshot, seeds, other = NULL) {
  seen <- frontier <- sort_keys(seeds)
  neighbours <- function(graph) {
    labels <- index_strings(lapply(graph$parts[frontier], function(x) x$labels))
    index_neighbours(graph$reverse, labels)
  }
  while (length(frontier)) {
    next_nodes <- c(neighbours(snapshot), if (!is.null(other)) neighbours(other))
    frontier <- setdiff(next_nodes, seen)
    seen <- c(seen, frontier)
  }
  sort_keys(seen)
}

# A removed edge can expose another edge that only exists in the new
# graph. Follow both snapshots at every step, including path-only changes.
index_affected <- function(base, head, scripts, paths) {
  labels <- index_path_labels(paths)
  seeds <- c(scripts, index_neighbours(base$reverse, labels), index_neighbours(head$reverse, labels))
  index_closure(base, seeds, head)
}

# An overlay replaces whole components. A disappeared script has no row
# in the replacement, so detached readers and writers cannot leak through.
index_merge <- function(base, update, selected) {
  kept <- base$parts[setdiff(names(base$parts), selected)]
  parts <- c(kept, update$parts)
  parts <- parts[sort_keys(names(parts))]
  unaffected <- Filter(function(w) !any(index_strings(w$scripts) %in% selected), base$warnings)
  warnings <- c(unname(unaffected), update$warnings)
  key <- vapply(warnings, function(x) x$key, "")
  watched <- sort_keys(index_strings(lapply(parts, function(x) x$watch)))
  probes <- base$probes
  probes[names(update$probes)] <- update$probes
  list(
    contract = base$contract, listed = update$listed, parts = parts,
    warnings = warnings[order(enc2utf8(key), method = "radix")],
    probes = probes[watched], reverse = index_reverse(parts)
  )
}

index_delta <- function(base, head) {
  scripts <- sort_keys(union(names(base$parts), names(head$parts)))
  changed <- scripts[vapply(scripts, function(script) {
    old <- base$parts[[script]]$script
    new <- head$parts[[script]]$script
    !identical(old, new)
  }, logical(1))]
  paths <- sort_keys(union(names(base$probes), names(head$probes)))
  signatures <- function(snapshot) vapply(snapshot$probes[paths], function(x) x$signature %or% "", "")
  files <- paths[signatures(base) != signatures(head)]
  list(scripts = changed, paths = files)
}

index_dirty <- function(session, snapshot) {
  paths <- names(snapshot$parts)
  listed <- session$inventory$scripts
  old <- index_strings(snapshot$listed)
  hashes <- index_script_hashes(session$root, paths)
  modified <- paths[vapply(paths, function(path) {
    is.na(hashes[[path]]) || !identical(hashes[[path]], snapshot$parts[[path]]$script$md5)
  }, logical(1))]
  probes <- index_probes(names(snapshot$probes), session$root)
  files <- names(probes)[vapply(seq_along(probes), function(j) {
    !identical(probes[[j]]$signature, snapshot$probes[[j]]$signature)
  }, logical(1))]
  readers <- if (length(files)) index_neighbours(snapshot$reverse, paste0("path:", files))
  sort_keys(c(modified, setdiff(listed, old), setdiff(old, listed), readers))
}
