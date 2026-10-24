astr_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  tryCatch({
    if (!length(args) || identical(args, "--help")) {
      cat("Usage: astr scan ROOT [--output FILE] [--include PATH] [--exclude PATH] [--max-expansions N] [--strict]\n",
          "Paths for --include and --exclude are relative to ROOT; both options may repeat.\n",
          "Without --output, JSON is written to stdout. Target code is never executed.\n",
          "Exit: 0 report produced, 1 diagnostics/warning findings with --strict, 2 tool/configuration error.\n", sep = "")
      return(0L)
    }
    if (length(args) < 2L || args[[1L]] != "scan") stop("Expected: scan ROOT. Use --help.", call. = FALSE)
    root <- args[[2L]]
    include <- exclude <- character()
    output <- ""
    strict <- FALSE
    max_expansions <- 100L
    i <- 3L
    while (i <= length(args)) {
      option <- args[[i]]
      if (option == "--strict") {
        strict <- TRUE
        i <- i + 1L
        next
      }
      if (!option %in% c("--include", "--exclude", "--output", "--max-expansions") || i == length(args)) {
        stop("Unknown option or missing value: ", option, call. = FALSE)
      }
      value <- args[[i + 1L]]
      if (option == "--include") include <- c(include, value)
      if (option == "--exclude") exclude <- c(exclude, value)
      if (option == "--output") output <- value
      if (option == "--max-expansions") max_expansions <- suppressWarnings(as.numeric(value))
      i <- i + 2L
    }
    if (nzchar(output)) {
      root_abs <- normalizePath(root, winslash = "/", mustWork = TRUE)
      if (!dir.exists(dirname(output)) && !dir.create(dirname(output), recursive = TRUE)) {
        stop("Could not create the output directory.", call. = FALSE)
      }
      output_abs <- file.path(normalizePath(dirname(output), winslash = "/", mustWork = TRUE), basename(output))
      if (is_within(output_abs, root_abs)) exclude <- c(exclude, substring(output_abs, nchar(root_abs) + 2L))
    }
    result <- audit_project(root, include, exclude, max_expansions)
    write_audit(result, output)
    if (strict && (length(result$diagnostics) || result$summary$warning_findings > 0L)) 1L else 0L
  }, error = function(error) {
    cat("astr: ", conditionMessage(error), "\n", sep = "", file = stderr())
    2L
  })
}
