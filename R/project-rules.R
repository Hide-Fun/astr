io_rule_fields <- c(
  "package", "name", "argument", "operation", "resource", "formals",
  "template", "literal_input", "runtime_target", "runtime_effect"
)

validate_io_rules <- function(rules, json = FALSE) {
  if (!is.list(rules) || (length(rules) &&
      (is.null(names(rules)) || anyNA(names(rules)) || anyDuplicated(names(rules))))) {
    stop("I/O rules must be an object keyed by package::name.", call. = FALSE)
  }
  scalar <- function(x) is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
  flag <- function(x) is.logical(x) && length(x) == 1L && !is.na(x)
  for (key in names(rules)) {
    value <- rules[[key]]
    if (!is.list(value) || !setequal(names(value), io_rule_fields) || anyDuplicated(names(value))) {
      stop("Invalid fields for I/O rule ", key, ".", call. = FALSE)
    }
    if (json && (!is.list(value$formals) || !is.null(names(value$formals)))) {
      stop("formals must be a JSON array in I/O rule ", key, ".", call. = FALSE)
    }
    if (is.list(value$formals) && all(vapply(value$formals, scalar, logical(1)))) {
      value$formals <- unlist(value$formals, use.names = FALSE)
    }
    if (!all(vapply(value[c("package", "name", "argument", "operation", "resource")], scalar, logical(1))) ||
        !identical(key, paste(value$package, value$name, sep = "::")) ||
        grepl("::", value$package, fixed = TRUE) || grepl("::", value$name, fixed = TRUE) ||
        !value$operation %in% c("read", "write", "delete", "copy", "move") ||
        !value$resource %in% c("data", "code", "plot", "search") ||
        (value$resource == "code" && value$operation != "read") ||
        !is.character(value$formals) || anyNA(value$formals) || any(!nzchar(value$formals)) ||
        anyDuplicated(value$formals) || !value$argument %in% setdiff(value$formals, "...") ||
        !flag(value$template) || !flag(value$literal_input) ||
        (!is.null(value$runtime_target) && !scalar(value$runtime_target)) ||
        (!is.null(value$runtime_effect) && !(scalar(value$runtime_effect) &&
          value$runtime_effect %in% c("read", "replace", "append_argument", "delete", "transfer", "workbook_write", "plot_save", "dataset", "search", "device_open", "stream_open")))) {
      stop("Invalid signature or operation for I/O rule ", key, ".", call. = FALSE)
    }
    rules[[key]] <- value[io_rule_fields]
  }
  rules
}

project_io_rules <- function(root) {
  builtin <- validate_io_rules(io_rules())
  path <- file.path(root, ".astr", "rules.json")
  if (!file.exists(path)) return(list(rules = builtin, explicit = character()))
  if (!is_within(normalizePath(path, winslash = "/", mustWork = TRUE), root)) {
    stop("The project I/O rules must resolve inside the project.", call. = FALSE)
  }
  input <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  if (is.null(names(input))) {
    stop(".astr/rules.json must be a JSON object keyed by package::name.", call. = FALSE)
  }
  explicit <- validate_io_rules(input, json = TRUE)
  keys <- sort_keys(names(explicit))
  builtin[keys] <- explicit[keys]
  list(rules = builtin, explicit = keys)
}

reconcile_io_rules <- function(explicit, derived, explicit_operand) {
  matching <- vapply(derived, function(candidate) {
    identical(candidate$operation, explicit$operation) &&
      identical(candidate$resource, explicit$resource) &&
      !is.null(candidate$path_operand) && identical(candidate$path_operand, explicit_operand)
  }, logical(1))
  derived_keys <- sort_keys(vapply(
    if (any(matching)) derived[matching] else derived,
    `[[`, "", "derived_rule"
  ))
  explicit$rule_evidence <- list(explicit = explicit$rule, derived = as.list(derived_keys))
  if (any(matching)) {
    explicit$derived_rule <- derived_keys[[1L]]
    resolved <- Filter(function(item) {
      !length(item$path$unresolved) && length(item$path$candidates) == 1L
    }, derived[matching])
    removed_reasons <- character()
    if (length(resolved) == 1L && length(explicit$path$unresolved)) {
      path <- resolved[[1L]]$path
      path[c("expression", "literal")] <- explicit$path[c("expression", "literal")]
      removed_reasons <- vapply(explicit$path$unresolved, `[[`, "", "reason")
      explicit$path <- finish_path_result(path)
    }
    return(list(record = explicit, remaining = derived[!matching], removed_reasons = removed_reasons))
  }

  explicit$path[c("anchored_path", "base_directory")] <- list(NULL, NULL)
  explicit$path$candidates <- list()
  explicit$path$unresolved <- list(list(
    reason = "rule_conflict", when = list(), reachability = "potential"
  ))
  explicit$path$reason <- "rule_conflict"
  explicit$path$resolution <- "unresolved"
  pointer <- paste0("/", gsub("/", "~1", gsub("~", "~0", explicit$rule, fixed = TRUE), fixed = TRUE))
  verdict <- audit_determination(
    "undetermined", "identity_unresolved", "rule_conflict", pointer, input = "rules"
  )
  key <- finding_key("rule_conflict", c(explicit$key, explicit$rule, derived_keys))
  finding <- c(list(
    key = key, code = "rule_conflict", severity = "warning",
    message = "The explicit and derived I/O rules disagree for this call.",
    scripts = list(explicit$script), io_ids = list(explicit$id),
    access_ids = list(), file_ids = list(), dependency_ids = list(), cycle_ids = list(),
    rule_evidence = explicit$rule_evidence
  ), verdict)
  list(
    record = explicit, remaining = list(), finding = finding,
    evaluation = c(list(code = "rule_conflict", key = key), verdict)
  )
}
