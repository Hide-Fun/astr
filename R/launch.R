# A launch file is a declaration, not a script. Read only a local JSON file
# and never pass supplied code, regular expressions or functions to R.
declaration_input <- function(value, label) {
  if (is.character(value) && length(value) == 1L && !is.na(value) &&
      file.exists(value) && !dir.exists(value)) {
    bytes <- readBin(value, "raw", n = file.size(value))
    value <- jsonlite::parse_json(rawToChar(bytes), simplifyVector = FALSE)
    declaration_json_shape(value, label)
  }
  if (!is.list(value) || is.null(names(value))) {
    stop(label, " must be an object or a local JSON file.", call. = FALSE)
  }
  value
}

# R callers may supply character vectors directly. A JSON file must still
# distinguish a scalar, an array of one item, and an empty object.
declaration_json_shape <- function(value, label) {
  object <- function(x, arrays = character()) {
    if (!is.list(x) || is.null(names(x))) stop("Expected a JSON object in ", label, ".", call. = FALSE)
    for (key in intersect(arrays, names(x))) {
      if (!is.list(x[[key]]) || !is.null(names(x[[key]]))) {
        stop(key, " must be a JSON array.", call. = FALSE)
      }
    }
  }
  if (label == "intent") return(object(value, c("scripts", "expected_inputs", "expected_outputs")))
  object(value)
  for (group in intersect(names(value), c("settings", "path_helpers", "wrappers"))) {
    object(value[[group]])
    for (item in value[[group]]) {
      object(item, c("args", "formals", "paths"))
      if ("bindings" %in% names(item)) object(item$bindings)
    }
  }
  invisible(NULL)
}

declaration_fields <- function(x, allowed, required = character(), label = "Declaration") {
  if (!is.list(x) || (length(x) && is.null(names(x))) ||
      anyNA(names(x)) || any(!nzchar(names(x))) || anyDuplicated(names(x)) ||
      !all(names(x) %in% allowed) || !all(required %in% names(x)) ||
      any(vapply(x, is.null, logical(1)))) {
    stop("Invalid ", label, " fields. Expected ", paste(allowed, collapse = ", "), ".", call. = FALSE)
  }
}

declaration_strings <- function(x, label, empty = TRUE, unique = TRUE) {
  if ((!is.character(x) && !is.list(x)) || !is.null(names(x))) {
    stop(label, " must be an array of strings.", call. = FALSE)
  }
  result <- plan_characters(x, label)
  if ((!empty && !length(result)) || any(!nzchar(result)) ||
      (unique && anyDuplicated(result))) {
    stop("Invalid ", label, " values.", call. = FALSE)
  }
  result
}

launch_fields <- function(template) {
  matches <- gregexpr("\\{[[:alnum:]_.]+\\}", template, perl = TRUE)
  found <- regmatches(template, matches)[[1L]]
  regmatches(template, matches) <- list(rep("", length(found)))
  if (grepl("[{}]", template)) stop("Malformed launch template.", call. = FALSE)
  substring(found, 2L, nchar(found) - 1L)
}

launch_expand <- function(template, values, limit) {
  fields <- launch_fields(template)
  if (length(fields) > limit) return(NULL)
  matches <- gregexpr("\\{[[:alnum:]_.]+\\}", template, perl = TRUE)
  result <- lapply(fields, function(name) values[[name]])
  if (any(vapply(result, function(value) {
    !is.atomic(value) || length(value) != 1L || is.na(value)
  }, logical(1)))) return(NULL)
  text <- vapply(result, as.character, "")
  if (sum(nchar(c(template, text), type = "bytes")) > 1048576) return(NULL)
  regmatches(template, matches) <- list(text)
  template
}

launch_declaration <- function(launch, root, limit, rules) {
  if (is.null(launch)) return(NULL)
  data <- declaration_input(launch, "launch")
  declaration_fields(data, c("settings", "path_helpers", "wrappers", "evidence"), "settings", "launch")
  if (!length(data$settings)) stop("Specify at least one launch script.", call. = FALSE)
  for (group in names(data)) declaration_fields(data[[group]], names(data[[group]]), label = group)
  reserved <- c("root", "script", "cwd")
  helpers <- data$path_helpers %or% list()
  wrappers <- data$wrappers %or% list()
  functions <- c(names(helpers), names(wrappers))
  if (anyDuplicated(functions) || any(!grepl("^[[:alpha:].][[:alnum:]_.]*$", functions)) ||
      any(functions %in% c(path_functions(), vapply(rules, function(x) x$name, ""),
                            "commandArgs", "normalizePath", "grep", "sub", "length", "getwd"))) {
    stop("Launch helper or wrapper conflicts with an existing rule.", call. = FALSE)
  }
  prepare <- function(value, wrapper) {
    fields <- if (wrapper) c("formals", "paths", "operation") else c("formals", "path")
    declaration_fields(value, c(fields, if (wrapper) "resource"), fields, "launch function")
    value$formals <- declaration_strings(value$formals, "formals")
    if (any(value$formals %in% reserved) || any(!grepl("^[[:alpha:].][[:alnum:]_.]*$", value$formals)) ||
        ("..." %in% value$formals && utils::tail(value$formals, 1L) != "...")) {
      stop("Invalid or reserved launch formal.", call. = FALSE)
    }
    if (wrapper) {
      value$paths <- declaration_strings(value$paths, "wrapper paths", empty = FALSE)
      value$resource <- value$resource %or% "data"
      if (!is.character(value$operation) || length(value$operation) != 1L ||
          !value$operation %in% c("read", "write") ||
          !is.character(value$resource) || length(value$resource) != 1L ||
          !value$resource %in% c("plot", "data") || length(value$paths) > limit) {
        stop("Invalid launch wrapper or too many output paths.", call. = FALSE)
      }
    } else {
      if (!is.character(value$path) || length(value$path) != 1L || !nzchar(value$path)) {
        stop("Expected a path template.", call. = FALSE)
      }
      value$paths <- value$path
    }
    used <- unique(unlist(lapply(value$paths, launch_fields), use.names = FALSE))
    if (!all(used %in% c(reserved, value$formals))) {
      stop("Unknown argument in launch template.", call. = FALSE)
    }
    value$fields <- intersect(value$formals, used)
    value
  }
  helpers <- lapply(helpers, prepare, wrapper = FALSE)
  wrappers <- lapply(wrappers, prepare, wrapper = TRUE)
  for (name in names(wrappers)) {
    wrappers[[name]] <- c(wrappers[[name]], list(
      package = "launch", name = name, argument = "", template = FALSE, literal_input = FALSE
    ))
  }
  names(wrappers) <- if (length(wrappers)) paste0("launch::", names(wrappers))
  profiles <- list()
  for (path in names(data$settings)) {
    if (!valid_policy_path(path, FALSE)) stop("Invalid launch script path.", call. = FALSE)
    item <- data$settings[[path]]
    declaration_fields(item, c("working_directory", "args", "bindings"), label = "launch script")
    wd <- plan_working_directory(item$working_directory %or% ".")
    directory <- if (wd == ".") root else file.path(root, wd)
    if (!dir.exists(directory) ||
        !is_within(normalizePath(directory, winslash = "/", mustWork = TRUE), root)) {
      stop("Launch working directory must exist inside the project.", call. = FALSE)
    }
    if (!is.null(names(item$args))) stop("Launch args must be an array.", call. = FALSE)
    args <- plan_characters(item$args %or% character(), "launch args")
    constants <- list(root = root, script = file.path(root, path), cwd = directory)
    bindings <- item$bindings %or% list()
    declaration_fields(bindings, names(bindings), label = "launch bindings")
    bindings <- lapply(bindings, function(templates) {
      templates <- declaration_strings(templates, "binding", empty = FALSE, unique = FALSE)
      if (length(templates) > limit) stop("Too many launch binding values.", call. = FALSE)
      result <- lapply(templates, function(template) {
        if (!all(launch_fields(template) %in% reserved)) stop("Invalid launch binding.", call. = FALSE)
        launch_expand(template, constants, limit)
      })
      text <- unlist(result, use.names = FALSE)
      if (length(text) != length(templates) || sum(nchar(text, type = "bytes")) > 1048576) {
        stop("Launch binding exceeds the expansion limit.", call. = FALSE)
      }
      known_value(text)
    })
    profiles[[path]] <- list(
      working_directory = wd, args = args, constants = constants,
      bindings = bindings, helpers = helpers
    )
  }
  if (!is.null(data$evidence)) check_evidence(data, root, rules)
  list(profiles = profiles, wrappers = wrappers, evidence = data$evidence, hash = astr_hash(key_components(data))[[1L]])
}

launch_plan_settings <- function(spec, settings) {
  if (!is.list(settings)) stop("Invalid plan settings.", call. = FALSE)
  for (script in names(spec$profiles)) {
    declared <- spec$profiles[[script]][c("working_directory", "args")]
    override <- settings[[script]]
    if (!is.null(override)) {
      declaration_fields(override, names(declared), label = "plan setting")
      if (!is.null(override$args)) override$args <- plan_characters(override$args, "script args")
      if (!identical(override, declared[names(override)])) {
        stop("Plan settings conflict with launch declarations for ", script, ".", call. = FALSE)
      }
    }
    settings[[script]] <- declared
  }
  settings
}

launch_paths <- function(expr, rule, profile, recur, limit) {
  matched <- match_io_arguments(expr, rule)
  fail <- unknown_value("launch_arguments_unresolved")
  if (is.null(matched) || (!"..." %in% rule$formals && any(!nzchar(matched$names)))) return(fail)
  values <- profile$constants
  for (field in rule$fields) {
    ids <- if (field == "...") which(!matched$names %in% rule$formals) else which(matched$names == field)
    if (!length(ids) || length(ids) > limit) return(fail)
    evaluated <- lapply(matched$args[ids], recur)
    if (any(vapply(evaluated, function(x) {
      x$kind != "constant" || length(x$value) != 1L || is.na(x$value)
    }, logical(1)))) return(fail)
    parts <- vapply(evaluated, function(x) as.character(x$value), "")
    if (sum(nchar(parts, type = "bytes")) > 1048576) return(unknown_value("expansion_limit"))
    values[[field]] <- paste(parts, collapse = "/")
  }
  result <- lapply(rule$paths, launch_expand, values = values, limit = limit)
  if (any(vapply(result, is.null, logical(1))) ||
      sum(nchar(unlist(result), type = "bytes")) > 1048576) return(unknown_value("expansion_limit"))
  known_value(unlist(result, use.names = FALSE))
}

# Recognize only the literal Rscript --file convention. Never expose this
# process's arguments or invoke an arbitrary regex or filesystem resolver.
launch_value <- function(expr, identity, profile, recur, limit, env, shadows) {
  name <- identity$name
  if (is.null(name) || (!is.null(identity$package) && identity$package != "base") ||
      (is.null(identity$package) && name %in% c(names(env), shadows))) return(NULL)
  helper <- if (is.null(identity$package)) profile$helpers[[name]]
  if (!is.null(helper)) return(launch_paths(expr, helper, profile, recur, limit))
  args <- as.list(expr)[-1L]
  if (name == "commandArgs" && isTRUE(profile$automatic)) return(unknown_value("undeclared_args"))
  if (name == "commandArgs" && length(args) == 1L && isTRUE(args[[1L]]) &&
      (is.null(names(args)) || identical(names(args), "trailingOnly"))) {
    if (length(profile$args) > limit || sum(nchar(profile$args, type = "bytes")) > 1048576) {
      return(unknown_value("expansion_limit"))
    }
    return(known_value(profile$args))
  }
  if (name == "grep" && length(args) == 3L && identical(args[[1L]], "^--file=") &&
      identical(names(args), c("", "", "value")) && isTRUE(args[[3L]]) &&
      any(vapply(list(quote(commandArgs()), quote(commandArgs(FALSE)),
                      quote(commandArgs(trailingOnly = FALSE))), identical, logical(1), args[[2L]])) &&
      !"commandArgs" %in% c(names(env), shadows)) {
    values <- c(paste0("--file=", profile$constants$script), grep("^--file=", profile$args, value = TRUE))
    if (length(values) > limit || sum(nchar(values, type = "bytes")) > 1048576) {
      return(unknown_value("expansion_limit"))
    }
    return(known_value(values))
  }
  if (name == "sub" && length(args) == 3L && is.null(names(args)) &&
      identical(args[[1L]], "^--file=") && identical(args[[2L]], "")) {
    value <- recur(args[[3L]])
    if (value$kind == "constant" && is.character(value$value)) return(known_value(sub("^--file=", "", value$value)))
  }
  if (name == "normalizePath" && length(args) &&
      (is.null(names(args)) || names(args)[[1L]] == "")) {
    options <- args[-1L]
    if (length(options) && (is.null(names(options)) || anyDuplicated(names(options)) ||
        !all(names(options) %in% c("winslash", "mustWork")) ||
        !identical(options$winslash %or% "/", "/") ||
        !is.logical(options$mustWork %or% TRUE))) return(NULL)
    value <- recur(args[[1L]])
    if (identical(value$value, profile$constants$script)) return(value)
  }
  if (name == "[[" && length(args) == 2L && is.null(names(args))) {
    value <- recur(args[[1L]])
    index <- recur(args[[2L]])$value
    if (value$kind == "constant" && is.atomic(value$value) && is.numeric(index) &&
        length(index) == 1L && is.finite(index) && index == floor(index) &&
        index > 0L && index <= length(value$value)) return(known_value(value$value[[index]]))
  }
  if (name == "length" && length(args) == 1L) {
    value <- recur(args[[1L]])
    if (value$kind == "constant") return(known_value(length(value$value)))
  }
  NULL
}
