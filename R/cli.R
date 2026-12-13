#' Run the Audit and Visualization Command Line Interface
#'
#' @description
#' Accepts \code{scan ROOT}, optionally followed by \code{--output FILE},
#' repeatable \code{--include PATH} and \code{--exclude PATH},
#' \code{--max-expansions N}, and \code{--strict}.
#' The \code{plan ROOT} command also accepts \code{--timeout SECONDS} and
#' \code{--config FILE}; config fields are order, skip, settings, timeout, rscript,
#' library_paths, and entrypoints_only. Neither scan nor plan executes target code.
#' The \code{run PLAN --output-dir DIRECTORY} command explicitly executes the plan,
#' optionally with \code{--strict}. Runtime requires macOS sandbox-exec or the Linux bubblewrap backend.
#' The \code{visualize AUDIT --output FILE} command creates standalone HTML from
#' saved static or runtime JSON, with optional \code{--baseline AUDIT} and \code{--title TEXT}.
#' It does not execute target code or require the original project or logs.
#' Use \code{--help} for usage. Without an output path scan and plan write JSON to
#' standard output. Run prints the saved audit path; target output goes to its logs.
#' Visualize prints the HTML output path.
#' The \code{diff BASE_AUDIT HEAD_AUDIT} command compares saved audits and accepts
#' \code{--output FILE}. Incompatible inputs return status 2 with JSON reasons.
#' The \code{baseline ROOT --output FILE} command saves comparison inputs and
#' findings. The \code{check ROOT} command accepts \code{--baseline FILE},
#' \code{--fail-on new|any|none} and \code{--output FILE}.
#' The \code{impact AUDIT file:start-end} command traces affected entities.
#' Use \code{--diff} to read a patch from standard input, optionally with
#' \code{--base-audit FILE} for base-side changes.
#' The \code{context TARGET} command accepts \code{--audit FILE}
#' and \code{--format json|brief}.
#' Scan, plan, baseline, and check accept \code{--cache DIR}, \code{--no-cache},
#' \code{--cache-limit N}, \code{--jobs N}, and \code{--launch FILE}. Tool errors go to standard error.
#' Use \code{--option=VALUE} for values beginning with \code{--}. Only include and exclude may repeat.
#'
#' @param args Character vector of command line arguments.
#'
#' @returns
#' Integer exit status: 0 for scan/plan/HTML production or successful execution, 1 for
#' target failures or strict diagnostics/warning findings, and 2 for configuration,
#' launch, observation, process-control, or tool failures.
#' Informational findings alone do not cause status 1.
#' The function does not terminate the R session.
#'
#' @export
astr_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  tryCatch(
    {
      if (!length(args) || identical(args, "--help")) {
        cat(
          "Usage: astr scan ROOT [--output FILE] [--include PATH] [--exclude PATH] [--max-expansions N] [--strict]\n",
          "       astr plan ROOT [scan options] [--timeout SECONDS] [--config FILE]\n",
          "       astr run PLAN --output-dir DIRECTORY [--strict] [--hash-outputs]\n",
          "       astr visualize AUDIT --output FILE [--baseline AUDIT] [--title TEXT]\n",
          "       astr diff BASE_AUDIT HEAD_AUDIT [--output FILE]\n",
          "       astr diff|impact --git ROOT BASE_REF HEAD_REF [--output FILE]\n",
          "       astr baseline ROOT --output FILE\n",
          "       astr check ROOT [--baseline FILE] [--fail-on new|any|none] [--output FILE]\n",
          "       astr impact AUDIT (file:start-end ... | --diff) [--base-audit FILE] [--depth N] [--output FILE]\n",
          "       astr context TARGET [--audit FILE] [--format json|brief]\n",
          "Scan/plan/baseline/check options: --cache DIR | --no-cache, --cache-limit N, --jobs N.\n",
          "Scan/plan/baseline/check options: --min-block-tokens N, --equivalence L0,L1,L2.\n",
          "Use --launch FILE to declare launch arguments, directories and path rules.\n",
          "Paths for --include and --exclude are relative to ROOT; both options may repeat. Use --option=VALUE for values starting with --.\n",
          "scan, plan, and visualize do not execute target code. run uses a fresh protected copy on macOS or Linux.\n",
          "Without --output, scan/plan JSON is written to stdout.\n",
          "Exit: 0 completed, 1 target failure or strict findings, 2 tool/configuration/observation failure.\n",
          sep = ""
        )
        return(0L)
      }
      if (
        length(args) < 2L ||
          !args[[1L]] %in% c("scan", "plan", "run", "visualize", "diff", "baseline", "check", "impact", "context")
      ) {
        stop(
          "Expected scan, plan, run, visualize, diff, baseline, check, impact, or context. Use --help.",
          call. = FALSE
        )
      }
      command <- args[[1L]]
      if (command %in% c("diff", "impact") && identical(args[2L], "--git")) {
        return(git_audit_cli(command, args[-c(1L, 2L)]))
      }
      if (command == "impact") return(impact_cli(args[-1L]))
      if (command == "context") return(context_cli(args[-1L]))
      if (command %in% c("baseline", "check")) {
        return(audit_guard_cli(command, args[[2L]], args[-c(1L, 2L)]))
      }
      if (command == "diff") {
        if (length(args) != 3L &&
            !(length(args) == 5L && identical(args[[4L]], "--output"))) {
          stop("diff requires BASE_AUDIT HEAD_AUDIT, optionally with --output FILE.",
            call. = FALSE
          )
        }
        result <- diff_audits(args[[2L]], args[[3L]])
        write_json_document(result, if (length(args) == 5L) args[[5L]] else "")
        return(if (result$status == "completed") 0L else 2L)
      }
      if (command == "visualize") {
        options <- list()
        i <- 3L
        while (i <= length(args)) {
          option <- args[[i]]
          if (
            !option %in% c("--output", "--baseline", "--title") ||
              i == length(args) ||
              !is.null(options[[option]])
          ) {
            stop(
              "visualize requires --output FILE, optionally with --baseline AUDIT and --title TEXT.",
              call. = FALSE
            )
          }
          options[[option]] <- args[[i + 1L]]
          i <- i + 2L
        }
        if (is.null(options[["--output"]])) {
          stop("visualize requires --output FILE.", call. = FALSE)
        }
        file <- write_visualization(
          args[[2L]],
          options[["--output"]],
          options[["--baseline"]],
          options[["--title"]]
        )
        cat(file, "\n", sep = "")
        return(0L)
      }
      if (command == "run") {
        output_dir <- NULL
        strict <- FALSE
        hash_outputs <- FALSE
        i <- 3L
        while (i <= length(args)) {
          if (args[[i]] == "--strict") {
            strict <- TRUE
            i <- i + 1L
            next
          }
          if (args[[i]] == "--hash-outputs") {
            hash_outputs <- TRUE
            i <- i + 1L
            next
          }
          if (
            args[[i]] != "--output-dir" ||
              i == length(args) ||
              !is.null(output_dir)
          ) {
            stop(
              "run requires --output-dir DIRECTORY, optionally with --strict or --hash-outputs.",
              call. = FALSE
            )
          }
          output_dir <- args[[i + 1L]]
          i <- i + 2L
        }
        if (is.null(output_dir)) {
          stop("run requires --output-dir DIRECTORY.", call. = FALSE)
        }
        result <- run_audit(args[[2L]], output_dir, hash_outputs = hash_outputs)
        cat(
          file.path(dirname(result$runtime$workspace), "audit.json"),
          "\n",
          sep = ""
        )
        if (result$status == "partial") {
          return(2L)
        }
        unsuccessful <- any(vapply(
          result$runtime$runs,
          function(x) !x$status %in% c("succeeded", "excluded"),
          logical(1)
        ))
        return(
          if (
            unsuccessful ||
              (strict &&
                (length(result$diagnostics) ||
                  result$summary$warning_findings > 0L))
          ) {
            1L
          } else {
            0L
          }
        )
      }
      root <- args[[2L]]
      options <- parse_audit_cli_options(
        args[-c(1L, 2L)],
        valued = c("--output", if (command == "plan") c("--timeout", "--config")),
        flags = "--strict"
      )
      include <- options[["--include"]] %or% character()
      exclude <- options[["--exclude"]] %or% character()
      output <- options[["--output"]] %or% ""
      strict <- isTRUE(options[["--strict"]])
      max_expansions <- suppressWarnings(as.numeric(options[["--max-expansions"]] %or% 100L))
      config_file <- options[["--config"]]
      timeout <- if (!is.null(options[["--timeout"]])) {
        suppressWarnings(as.numeric(options[["--timeout"]]))
      }
      if (nzchar(output)) {
        root_abs <- normalizePath(root, winslash = "/", mustWork = TRUE)
        if (
          !dir.exists(dirname(output)) &&
            !dir.create(dirname(output), recursive = TRUE)
        ) {
          stop("Could not create the output directory.", call. = FALSE)
        }
        output_abs <- file.path(
          normalizePath(dirname(output), winslash = "/", mustWork = TRUE),
          basename(output)
        )
        if (is_within(output_abs, root_abs)) {
          relative_output <- substring(output_abs, nchar(root_abs) + 2L)
          if (is.null(excluded_by(relative_output, c(".astr", exclude)))) {
            exclude <- c(exclude, relative_output)
          }
        }
      }
      if (command == "plan") {
        config <- if (is.null(config_file)) {
          list()
        } else {
          jsonlite::fromJSON(config_file, simplifyVector = FALSE)
        }
        if (
          !is.list(config) ||
            (length(config) && is.null(names(config))) ||
            any(
              !names(config) %in%
                c(
                  "order",
                  "skip",
                  "settings",
                  "timeout",
                  "rscript",
                  "library_paths",
                  "entrypoints_only"
                )
            )
        ) {
          stop(
            "Plan config supports order, skip, settings, timeout, rscript, library_paths, and entrypoints_only.",
            call. = FALSE
          )
        }
        if (!is.null(timeout)) {
          config$timeout <- timeout
        }
        plan <- do.call(
          plan_audit,
          c(
            list(
              root = root,
              include = include,
              exclude = exclude,
              max_expansions = max_expansions,
              launch = options[["--launch"]],
              cache = summary_cache_option(options),
              cache_limit = suppressWarnings(as.numeric(options[["--cache-limit"]] %or% 10000L)),
              jobs = suppressWarnings(as.numeric(options[["--jobs"]] %or% 1L)),
              min_block_tokens = suppressWarnings(as.numeric(options[["--min-block-tokens"]] %or% 8L)),
              equivalence_levels = equivalence_cli_levels(options[["--equivalence"]])
            ),
            config
          )
        )
        write_plan(plan, output)
        result <- plan$audit
      } else {
        result <- audit_project(
          root, include, exclude, max_expansions,
          launch = options[["--launch"]],
          cache = summary_cache_option(options),
          cache_limit = suppressWarnings(as.numeric(options[["--cache-limit"]] %or% 10000L)),
          jobs = suppressWarnings(as.numeric(options[["--jobs"]] %or% 1L)),
          min_block_tokens = suppressWarnings(as.numeric(options[["--min-block-tokens"]] %or% 8L)),
          equivalence_levels = equivalence_cli_levels(options[["--equivalence"]])
        )
        write_audit(result, output)
      }
      if (
        strict &&
          (length(result$diagnostics) || result$summary$warning_findings > 0L)
      ) {
        1L
      } else {
        0L
      }
    },
    error = function(error) {
      cat("astr: ", conditionMessage(error), "\n", sep = "", file = stderr())
      2L
    }
  )
}


parse_audit_cli_options <- function(args, valued, flags = character()) {
  repeatable <- c("--include", "--exclude")
  valued <- c(valued, repeatable, "--cache", "--cache-limit", "--jobs",
              "--max-expansions", "--min-block-tokens", "--equivalence", "--launch")
  flags <- c(flags, "--no-cache")
  options <- list()
  i <- 1L
  while (i <= length(args)) {
    argument <- args[[i]]
    name <- sub("=.*$", "", argument)
    inline <- grepl("=", argument, fixed = TRUE)
    if (!name %in% c(valued, flags)) stop("Unknown option: ", name, call. = FALSE)
    if (name %in% names(options) && !name %in% repeatable) {
      stop("Repeated option: ", name, call. = FALSE)
    }
    if (name %in% flags) {
      if (inline) stop("Option takes no value: ", name, call. = FALSE)
      options[[name]] <- TRUE
    } else {
      if (inline) {
        value <- substring(argument, nchar(name) + 2L)
      } else {
        i <- i + 1L
        if (i > length(args) || startsWith(args[[i]], "--")) {
          stop("Expected a value for ", name, ".", call. = FALSE)
        }
        value <- args[[i]]
      }
      options[[name]] <- c(options[[name]], value)
    }
    i <- i + 1L
  }
  options
}
