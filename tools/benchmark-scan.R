#!/usr/bin/env Rscript

# Run from the checkout root. The synthetic scripts are inspected statically.
arguments <- commandArgs(trailingOnly = TRUE)
usage <- "Usage: Rscript tools/benchmark-scan.R OUTPUT [SCRIPTS IO_PER_SCRIPT SOURCE_DEPTH BRANCHES REPEATS]"
if (!length(arguments) || length(arguments) > 6L) {
  stop(usage, call. = FALSE)
}
defaults <- c(200L, 10L, 10L, 2L, 3L)
settings <- defaults
for (i in seq_len(length(arguments) - 1L)) {
  value <- suppressWarnings(as.integer(arguments[[i + 1L]]))
  if (is.na(value) || value < 1L || as.character(value) != arguments[[i + 1L]]) {
    stop(usage, call. = FALSE)
  }
  settings[[i]] <- value
}
names(settings) <- c("scripts", "io_per_script", "source_depth", "branches", "repeats")

benchmark_scan <- function(settings) {
  implementation <- new.env(parent = baseenv())
  for (file in sort(list.files("R", "\\.R$", full.names = TRUE), method = "radix")) {
    sys.source(file, envir = implementation)
  }
  root <- tempfile("astr-benchmark-")
  dir.create(root)
  on.exit(unlink(root, recursive = TRUE), add = TRUE)

  scripts <- sprintf("script-%05d.R", seq_len(settings[["scripts"]]))
  for (i in seq_along(scripts)) {
    operations <- sprintf(
      'saveRDS(NULL, "artifact-%05d-%05d.rds")',
      i, seq_len(settings[["io_per_script"]])
    )
    groups <- split(
      operations,
      (seq_along(operations) - 1L) %% settings[["branches"]]
    )
    branches <- unlist(lapply(groups, function(group) {
      c("if (flag) {", paste0("  ", group), "}")
    }), use.names = FALSE)
    next_script <- character()
    if (i < length(scripts) && i %% settings[["source_depth"]] != 0L) {
      next_script <- sprintf('source("%s")', scripts[[i + 1L]])
    }
    writeLines(c(next_script, branches), file.path(root, scripts[[i]]))
  }

  elapsed <- replicate(settings[["repeats"]], {
    timing <- system.time(audit <- implementation$audit_project(root))
    stopifnot(length(audit$scripts) == length(scripts))
    unname(timing[["elapsed"]])
  })
  cpu <- Sys.info()[["machine"]]
  if (Sys.info()[["sysname"]] == "Darwin") {
    brand <- suppressWarnings(system2(
      "sysctl", c("-n", "machdep.cpu.brand_string"),
      stdout = TRUE, stderr = FALSE
    ))
    if (length(brand) == 1L && nzchar(brand)) {
      cpu <- brand
    }
  }
  list(
    settings = as.list(settings),
    r_version = as.character(getRversion()),
    os = Sys.info()[["sysname"]],
    os_release = Sys.info()[["release"]],
    cpu = cpu,
    elapsed_seconds = as.list(elapsed),
    median_seconds = stats::median(elapsed)
  )
}

result <- benchmark_scan(settings)
output <- arguments[[1L]]
dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
jsonlite::write_json(result, output, auto_unbox = TRUE, pretty = TRUE)
print(result$elapsed_seconds)
