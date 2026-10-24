\name{astr_cli}
\alias{astr_cli}
\title{Run the Audit and Visualization Command Line Interface}
\usage{
astr_cli(args = commandArgs(trailingOnly = TRUE))
}
\arguments{
\item{args}{Character vector of command line arguments.}
}
\description{
Accepts \code{scan ROOT}, optionally followed by \code{--output FILE},
repeatable \code{--include PATH} and \code{--exclude PATH},
\code{--max-expansions N}, and \code{--strict}.
The \code{plan ROOT} command also accepts \code{--timeout SECONDS} and
\code{--config FILE}; config fields are order, skip, settings, timeout, rscript,
and library_paths. Neither scan nor plan executes target code.
The \code{run PLAN --output-dir DIRECTORY} command explicitly executes the plan,
optionally with \code{--strict}. Runtime currently requires macOS.
The \code{visualize AUDIT --output FILE} command creates standalone HTML from
saved runtime JSON, with optional \code{--baseline AUDIT} and \code{--title TEXT}.
It does not execute target code or require the original project or logs.
Use \code{--help} for usage. Without an output path scan and plan write JSON to
standard output. Run prints the saved audit path; target output goes to its logs.
Visualize prints the HTML output path.
Tool errors are written to standard error.
}
\value{
Integer exit status: 0 for scan/plan/HTML production or successful execution, 1 for
target failures or strict diagnostics/warning findings, and 2 for configuration,
launch, observation, process-control, or tool failures.
Informational findings alone do not cause status 1.
The function does not terminate the R session.
}
