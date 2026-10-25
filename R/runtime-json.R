runtime_snapshot_json <- function(value, cache) {
  if (!is.list(value) || !identical(value$schema_version, "0.4.2")) {
    stop("audit must be an astr audit result with schema version 0.4.2.", call. = FALSE)
  }
  to_json <- function(x) as.character(jsonlite::toJSON(x, auto_unbox = TRUE,
    null = "null", na = "null", pretty = TRUE, digits = NA))
  encode <- function(value, previous = NULL, object = FALSE) {
    if (!is.null(previous) && identical(value, previous$value)) return(previous)
    parts <- list()
    plain_list <- is.list(value) && !is.object(value) && is.null(dim(value))
    if (object && plain_list && length(value) && !is.null(names(value)) &&
        !anyNA(names(value)) && all(nzchar(names(value))) && !anyDuplicated(names(value))) {
      keys <- names(value)
      parts <- lapply(keys, function(key) {
        old <- previous$parts[[key]]
        part <- encode(value[[key]], old, object = identical(key, "runtime"))
        if (is.null(part$field)) {
          part$label <- old$label %or% to_json(key)
          part$field <- paste0("  ", part$label, ": ", gsub("\n", "\n  ", part$json, fixed = TRUE))
        }
        part
      })
      names(parts) <- keys
      fields <- vapply(parts, `[[`, "", "field")
      json <- paste0("{\n", paste(fields, collapse = ",\n"), "\n}")
      return(list(value = value, json = json, parts = parts, layout = "object"))
    } else if (plain_list && is.null(names(value))) {
      # Fixed boundaries let appends reuse earlier chunks. Comparing their R
      # values also catches changes to earlier versions and read candidates.
      starts <- if (length(value)) seq.int(1L, length(value), by = 256L) else integer()
      previous_parts <- if (identical(previous$layout, "array")) previous$parts else list()
      parts <- lapply(seq_along(starts), function(i) {
        items <- value[seq.int(starts[[i]], min(starts[[i]] + 255L, length(value)))]
        old <- if (i <= length(previous_parts)) previous_parts[[i]] else NULL
        if (!is.null(old) && identical(items, old$value)) return(old)
        json <- to_json(items)
        # Every nonempty plain list is a JSON array; keep its indented body.
        list(value = items, json = substr(json, 3L, nchar(json) - 2L))
      })
      json <- if (length(parts)) paste0("[\n",
        paste(vapply(parts, `[[`, "", "json"), collapse = ",\n"), "\n]") else "[]"
      return(list(value = value, json = json, parts = parts, layout = "array"))
    } else {
      json <- to_json(value)
    }
    list(value = value, json = json, parts = parts)
  }
  cache$document <- encode(value, cache$document, object = TRUE)
  cache$document$json
}
