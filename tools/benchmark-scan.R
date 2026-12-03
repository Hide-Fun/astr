#!/usr/bin/env Rscript

# Run from the checkout root. The synthetic scripts are inspected statically.
arguments <- commandArgs(trailingOnly = TRUE)
usage <- "Usage: Rscript tools/benchmark-scan.R OUTPUT [SCRIPTS IO_PER_SCRIPT SOURCE_DEPTH BRANCHES REPEATS scan|check]"
if (!length(arguments) || length(arguments) > 7L) {
  stop(usage, call. = FALSE)
}
defaults <- c(200L, 10L, 10L, 2L, 3L)
settings <- defaults
for (i in seq_len(min(length(arguments) - 1L, length(defaults)))) {
  value <- suppressWarnings(as.integer(arguments[[i + 1L]]))
  if (is.na(value) || value < 1L || as.character(value) != arguments[[i + 1L]]) {
    stop(usage, call. = FALSE)
  }
  settings[[i]] <- value
}
names(settings) <- c("scripts", "io_per_script", "source_depth", "branches", "repeats")

mode <- if (length(arguments) == 7L) arguments[[7L]] else "scan"
if (!mode %in% c("scan", "check")) {
  stop(usage, call. = FALSE)
}

benchmark_scan <- function(settings, mode) {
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

  cache_hits <- NULL
  if (mode == "check") {
    baseline <- implementation$baseline_audit(root)
    implementation$check_audit(root, baseline)
    edited <- file.path(root, scripts[[1L]])
    elapsed <- numeric(settings[["repeats"]])
    cache_hits <- integer(length(elapsed))
    for (i in seq_along(elapsed)) {
      cat(sprintf("# change %d\n", i), file = edited, append = TRUE)
      timing <- system.time(report <- implementation$check_audit(root, baseline))
      stopifnot(report$exit_code == 0L)
      elapsed[[i]] <- timing[["elapsed"]]
      cache_hits[[i]] <- sum(vapply(report$meta$nondeterministic$cache$scripts, function(x) {
        x$status == "hit"
      }, logical(1)))
      stopifnot(cache_hits[[i]] == length(scripts) - 1L)
    }
  } else {
    elapsed <- replicate(settings[["repeats"]], {
      timing <- system.time(audit <- implementation$audit_project(root))
      stopifnot(length(audit$scripts) == length(scripts))
      unname(timing[["elapsed"]])
    })
  }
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
    mode = mode,
    settings = as.list(settings),
    r_version = as.character(getRversion()),
    os = Sys.info()[["sysname"]],
    os_release = Sys.info()[["release"]],
    cpu = cpu,
    elapsed_seconds = as.list(elapsed),
    cache_hits = if (!is.null(cache_hits)) as.list(cache_hits),
    median_seconds = stats::median(elapsed)
  )
}

result <- benchmark_scan(settings, mode)
output <- arguments[[1L]]
dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
jsonlite::write_json(result, output, auto_unbox = TRUE, pretty = TRUE)
print(result$elapsed_seconds)
