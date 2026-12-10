runtime_json_fragments <- function(value, cache) {
  if (!is.list(value) || length(value$schema_version) != 1L ||
      !value$schema_version %in% c("0.4.2", .astr_audit_schema)) {
    stop(
      "audit must be an astr audit result with a supported schema version.",
      call. = FALSE
    )
  }
  to_json <- function(x) {
    yyjsonr::write_json_str(
      x,
      auto_unbox = TRUE,
      num_specials = "null",
      str_specials = "null",
      pretty = TRUE,
      digits = -1L
    )
  }
  # Let the encoder supply the final indentation, then remove only the wrappers.
  # Cached fragments can be written directly without reformatting their text.
  at_depth <- function(value, depth) {
    if (!depth) {
      return(to_json(value))
    }
    wrapped <- value
    for (i in seq_len(depth)) {
      wrapped <- list(`_` = wrapped)
    }
    json <- to_json(wrapped)
    prefix <- paste(
      vapply(
        seq_len(depth),
        function(i) {
          paste0("{\n", strrep(" ", 2L * i), '"_": ')
        },
        ""
      ),
      collapse = ""
    )
    suffix <- paste(
      vapply(
        rev(seq_len(depth) - 1L),
        function(i) {
          paste0("\n", strrep(" ", 2L * i), "}")
        },
        ""
      ),
      collapse = ""
    )
    substr(json, nchar(prefix) + 1L, nchar(json) - nchar(suffix))
  }
  encode <- function(value, previous = NULL, object = FALSE, depth = 0L) {
    if (
      !is.null(previous) &&
        identical(depth, previous$depth) &&
        identical(value, previous$value)
    ) {
      return(previous)
    }
    parts <- list()
    plain_list <- is.list(value) && !is.object(value) && is.null(dim(value))
    if (
      object &&
        plain_list &&
        length(value) &&
        !is.null(names(value)) &&
        !anyNA(names(value)) &&
        all(nzchar(names(value))) &&
        !anyDuplicated(names(value))
    ) {
      keys <- names(value)
      parts <- lapply(keys, function(key) {
        old <- previous$parts[[key]]
        part <- encode(
          value[[key]],
          old,
          object = identical(key, "runtime"),
          depth = depth + 1L
        )
        if (is.null(part$field)) {
          part$label <- old$label %or% to_json(key)
          part$field <- c(
            paste0(strrep(" ", 2L * (depth + 1L)), part$label, ": "),
            part$json
          )
        }
        part
      })
      names(parts) <- keys
      fields <- unlist(
        lapply(seq_along(parts), function(i) {
          c(if (i > 1L) ",\n", parts[[i]]$field)
        }),
        use.names = FALSE
      )
      json <- c("{\n", fields, paste0("\n", strrep(" ", 2L * depth), "}"))
      return(list(
        value = value,
        json = json,
        parts = parts,
        layout = "object",
        depth = depth
      ))
    } else if (plain_list && is.null(names(value))) {
      # Fixed boundaries let appends reuse earlier chunks. Comparing their R
      # values also catches changes to earlier versions and read candidates.
      starts <- if (length(value)) {
        seq.int(1L, length(value), by = 256L)
      } else {
        integer()
      }
      previous_parts <- if (
        identical(previous$layout, "array") &&
          identical(depth, previous$depth)
      ) {
        previous$parts
      } else {
        list()
      }
      parts <- lapply(seq_along(starts), function(i) {
        items <- value[seq.int(
          starts[[i]],
          min(starts[[i]] + 255L, length(value))
        )]
        old <- if (i <= length(previous_parts)) previous_parts[[i]] else NULL
        if (!is.null(old) && identical(items, old$value)) {
          return(old)
        }
        json <- at_depth(items, depth)
        # Every nonempty plain list is a JSON array; keep its indented body.
        list(
          value = items,
          json = substr(json, 3L, nchar(json) - 2L * depth - 2L)
        )
      })
      bodies <- unlist(
        lapply(seq_along(parts), function(i) {
          c(if (i > 1L) ",\n", parts[[i]]$json)
        }),
        use.names = FALSE
      )
      json <- if (length(parts)) {
        c("[\n", bodies, paste0("\n", strrep(" ", 2L * depth), "]"))
      } else {
        "[]"
      }
      return(list(
        value = value,
        json = json,
        parts = parts,
        layout = "array",
        depth = depth
      ))
    } else {
      json <- at_depth(value, depth)
    }
    list(value = value, json = json, parts = parts, depth = depth)
  }
  cache$document <- encode(value, cache$document, object = TRUE)
  cache$document$json
}
