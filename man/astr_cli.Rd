\name{astr_cli}
\alias{astr_cli}
\title{Run the Static Audit Command Line Interface}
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
Use \code{--help} for usage. Without an output path the report is written to
standard output. Tool errors are written to standard error.
}
\value{
Integer exit status: 0 if a report was produced, 1 if \code{--strict} was
selected and the report contains diagnostics or warning findings, or 2 for a
configuration or tool error. Informational findings alone do not cause status 1.
The function does not terminate the R session.
}
