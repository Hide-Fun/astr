io_rules <- function() {
  definitions <- list(
    base = list(read = c(readRDS = "file", load = "file", readLines = "con"),
                write = c(saveRDS = "file", save = "file", writeLines = "con"),
                source = c(source = "file", sys.source = "file")),
    utils = list(read = c(read.table = "file", read.csv = "file", read.csv2 = "file"),
                 write = c(write.table = "file", write.csv = "file", write.csv2 = "file")),
    grDevices = list(write = c(pdf = "file", postscript = "file", svg = "filename",
                               png = "filename", jpeg = "filename", tiff = "filename",
                               bmp = "filename")))
  rules <- list()
  for (package in names(definitions)) {
    for (operation in names(definitions[[package]])) {
      for (name in names(definitions[[package]][[operation]])) {
        signature_name <- if (name %in% c("write.csv", "write.csv2")) "write.table" else name
        rules[[paste(package, name, sep = "::")]] <- list(
          package = package, name = name,
          argument = unname(definitions[[package]][[operation]][[name]]),
          operation = if (operation == "source") "read" else operation,
          resource = if (operation == "source") "code" else if (package == "grDevices") "plot" else "data",
          formals = names(formals(getExportedValue(package, signature_name))),
          template = package == "grDevices",
          runtime_target = paste(package, if (name %in% c("read.csv", "read.csv2")) "read.table" else signature_name, sep = "::"),
          runtime_effect = if (package == "grDevices") "device_open" else if (operation == "write") {
            if (signature_name == "write.table") "append_argument" else "replace"
          } else "read")
      }
    }
  }
  rules
}

path_argument <- function(call, rule) {
  args <- as.list(call)[-1L]
  arg_names <- names(args)
  if (is.null(arg_names)) arg_names <- rep("", length(args))
  arg_names[is.na(arg_names)] <- ""
  # Spliced dots could supply or duplicate the path argument.
  if (any(vapply(args, function(x) missing(x) || identical(x, quote(expr = )) ||
                 identical(x, quote(...)), logical(1)))) {
    return(list(expr = NULL, reason = "argument_matching_unresolved"))
  }
  named <- arg_names[nzchar(arg_names)]
  if (anyDuplicated(named)) return(list(expr = NULL, reason = "argument_matching_unresolved"))
  signature <- rule$formals
  before_dots <- if ("..." %in% signature) utils::head(signature, match("...", signature) - 1L) else signature
  unknown_names <- setdiff(named, signature)
  if (any(vapply(unknown_names, function(x) any(startsWith(before_dots, x)), logical(1))) ||
      (length(unknown_names) && !"..." %in% signature)) {
    return(list(expr = NULL, reason = "argument_matching_unresolved"))
  }
  exact <- which(arg_names == rule$argument)
  if (length(exact)) return(list(expr = args[[exact]], reason = NULL))
  available <- setdiff(before_dots, named)
  position <- match(rule$argument, available)
  unnamed <- which(!nzchar(arg_names))
  if (is.na(position) || position > length(unnamed)) {
    return(list(expr = NULL, reason = "path_argument_omitted"))
  }
  list(expr = args[[unnamed[[position]]]], reason = NULL)
}
