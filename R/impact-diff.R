impact_patch_path <- function(text, prefix = NULL) {
  # Git escapes unusual path bytes as a quoted string. A parsed character
  # constant can be read directly without evaluating an expression.
  if (startsWith(text, '"')) {
    parsed <- tryCatch(parse(text = text, keep.source = FALSE), error = function(e) NULL)
    if (length(parsed) != 1L || !is.character(parsed[[1L]])) {
      stop("Invalid quoted path in unified diff.", call. = FALSE)
    }
    text <- enc2utf8(parsed[[1L]])
  } else {
    text <- sub("\\t.*$", "", text)
  }
  if (identical(text, "/dev/null")) return(NULL)
  if (!is.null(prefix) && startsWith(text, prefix)) {
    text <- substring(text, nchar(prefix) + 1L)
  }
  text
}

parse_impact_diff <- function(lines) {
  if (!is.character(lines) || anyNA(lines)) stop("diff must contain text lines.", call. = FALSE)
  result <- list(base = list(), head = list())
  add <- function(side, file, line = NULL) {
    if (is.null(file)) stop("Unified diff has a change without a file path.", call. = FALSE)
    requests <- result[[side]]
    n <- length(requests)
    if (n && !is.null(line) && identical(requests[[n]]$file, file) &&
        !is.null(requests[[n]]$end) && requests[[n]]$end + 1L == line) {
      requests[[n]]$end <- line
    } else {
      requests[[n + 1L]] <- list(file = file, start = line, end = line)
    }
    result[[side]] <<- requests
  }
  old <- new <- NULL
  git <- FALSE
  base_left <- head_left <- 0L
  for (line in sub("\\r$", "", lines)) {
    if (base_left || head_left) {
      marker <- substr(line, 1L, 1L)
      if (identical(marker, "\\")) next
      use_base <- marker %in% c(" ", "-")
      use_head <- marker %in% c(" ", "+")
      if ((!use_base && !use_head) || (use_base && !base_left) || (use_head && !head_left)) {
        stop("Unified diff hunk length does not match its header.", call. = FALSE)
      }
      if (identical(marker, "-")) add("base", old, base_line)
      if (identical(marker, "+")) add("head", new, head_line)
      if (use_base) {
        base_line <- base_line + 1
        base_left <- base_left - 1L
      }
      if (use_head) {
        head_line <- head_line + 1
        head_left <- head_left - 1L
      }
      next
    }
    if (startsWith(line, "diff --git ")) {
      git <- TRUE
      old <- new <- NULL
    } else if (startsWith(line, "rename from ")) {
      add("base", impact_patch_path(substring(line, 13L)))
    } else if (startsWith(line, "rename to ")) {
      add("head", impact_patch_path(substring(line, 11L)))
    } else if (startsWith(line, "--- ")) {
      old <- impact_patch_path(substring(line, 5L), if (git) "a/")
    } else if (startsWith(line, "+++ ")) {
      new <- impact_patch_path(substring(line, 5L), if (git) "b/")
    } else if (startsWith(line, "@@")) {
      header <- regmatches(line, regexec(
        "^@@ -([0-9]+)(,([0-9]+))? [+]([0-9]+)(,([0-9]+))? @@", line
      ))[[1L]]
      if (!length(header)) stop("Invalid unified diff hunk header.", call. = FALSE)
      numbers <- header[c(2L, 4L, 5L, 7L)]
      numbers[!nzchar(numbers)] <- "1"
      numbers <- suppressWarnings(as.integer(numbers))
      if (anyNA(numbers)) stop("Unified diff hunk range is too large.", call. = FALSE)
      base_line <- numbers[[1L]]
      base_left <- numbers[[2L]]
      head_line <- numbers[[3L]]
      head_left <- numbers[[4L]]
      if ((base_left && !base_line) || (head_left && !head_line)) {
        stop("Unified diff hunk has a nonempty side starting at line zero.", call. = FALSE)
      }
    }
  }
  if (base_left || head_left) stop("Unified diff ends inside a hunk.", call. = FALSE)
  result
}

impact_cli <- function(args) {
  audit <- args[[1L]]
  options <- list()
  ranges <- character()
  stdin_diff <- FALSE
  i <- 2L
  while (i <= length(args)) {
    option <- args[[i]]
    if (option == "--diff") {
      if (stdin_diff) stop("Repeated --diff.", call. = FALSE)
      stdin_diff <- TRUE
      i <- i + 1L
      next
    }
    if (!startsWith(option, "--")) {
      ranges <- c(ranges, option)
      i <- i + 1L
      next
    }
    if (!option %in% c("--base-audit", "--depth", "--output") ||
        i == length(args) || !is.null(options[[option]])) {
      stop("Unknown, repeated, or missing impact option: ", option, call. = FALSE)
    }
    options[[option]] <- args[[i + 1L]]
    i <- i + 2L
  }
  if (!stdin_diff && !length(ranges)) {
    stop("impact requires one or more file:start-end selections or --diff.", call. = FALSE)
  }
  diff <- if (stdin_diff) readLines(file("stdin"), warn = FALSE)
  result <- impact_audit(
    audit, ranges, diff, options[["--base-audit"]],
    suppressWarnings(as.numeric(options[["--depth"]] %or% 20L))
  )
  write_json_document(result, options[["--output"]] %or% "")
  0L
}
