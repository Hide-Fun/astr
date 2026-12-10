# Retain the original observations for readers that need elapsed time or the
# physical workspace. The report body uses stable paths and event identities.
canonical_runtime_audit <- function(audit) {
  if (!identical(audit$schema_version, .astr_audit_schema) ||
      !identical(audit$mode, "runtime") || !is.null(audit$meta$nondeterministic$runtime)) {
    return(audit)
  }
  workspace <- audit$runtime$workspace
  if (!is.character(workspace) || length(workspace) != 1L || is.na(workspace) ||
      !grepl("^/|^[A-Za-z]:[/\\\\]", workspace)) return(audit)
  directory <- dirname(workspace)
  fields <- list()
  collect <- function(path, original, stable) {
    fields[[length(fields) + 1L]] <<- list(path = as.list(path), value = original)
    stable
  }
  move <- function(value, path = character()) {
    field <- if (length(path)) utils::tail(path, 1L) else ""
    if (!is.null(value) && field %in% c("pid", "elapsed_seconds", "modified")) {
      return(collect(path, value, NULL))
    }
    if (field == "descendants_terminated" && length(value)) {
      return(collect(path, value, list()))
    }
    if (is.character(value) && length(value) == 1L && !is.na(value)) {
      if (identical(value, directory) || startsWith(value, paste0(directory, "/"))) {
        return(collect(path, value, paste0("{output_dir}", substring(value, nchar(directory) + 1L))))
      }
      if (field %in% c("message", "reason") && grepl(paste0(directory, "/"), value, fixed = TRUE)) {
        return(collect(path, value, gsub(paste0(directory, "/"), "{output_dir}/", value, fixed = TRUE)))
      }
      return(value)
    }
    if (!is.list(value) || !length(value)) return(value)
    for (i in seq_along(value)) {
      key <- if (is.null(names(value))) as.character(i) else names(value)[[i]]
      value[i] <- list(move(value[[i]], c(path, key)))
    }
    value
  }
  audit$runtime <- move(audit$runtime)
  audit$meta$nondeterministic$runtime <- list(output_directory = directory, fields = fields)
  audit
}

restore_runtime_metadata <- function(audit) {
  metadata <- audit$meta$nondeterministic$runtime
  if (is.null(metadata)) return(audit)
  path_key <- function(path) paste(path, collapse = "/")
  originals <- new.env(parent = emptyenv())
  for (entry in metadata$fields) {
    assign(path_key(entry$path), list(entry$value), originals)
  }
  restore <- function(value, path = "") {
    original <- if (nzchar(path)) get0(path, originals, inherits = FALSE)
    if (!is.null(original)) return(original[[1L]])
    if (is.list(value) && length(value)) {
      keys <- names(value) %or% as.character(seq_along(value))
      if (nzchar(path)) keys <- paste0(path, "/", keys)
      value[] <- Map(restore, value, keys)
    }
    value
  }
  audit$runtime <- restore(audit$runtime)
  audit$meta$nondeterministic$runtime <- NULL
  audit
}
