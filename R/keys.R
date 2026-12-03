# Hash a batch of UTF-8 strings or raw byte vectors in input order.
astr_hash <- function(values) {
  if (!length(values)) {
    return(character())
  }
  directory <- tempfile("astr-hash-")
  if (!dir.create(directory, mode = "0700")) {
    stop("Could not create the temporary hash directory.", call. = FALSE)
  }
  on.exit(unlink(directory, recursive = TRUE), add = TRUE)
  files <- file.path(directory, seq_along(values))
  for (i in seq_along(values)) {
    value <- values[[i]]
    if (!is.raw(value)) {
      value <- charToRaw(enc2utf8(value))
    }
    writeBin(value, files[[i]])
  }
  unname(tools::md5sum(files))
}
