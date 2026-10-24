\name{write_plan}
\alias{write_plan}
\title{Save an Execution Plan as JSON}
\usage{
write_plan(plan, file = "")
}
\arguments{
\item{plan}{An execution plan returned by \code{plan_audit()}.}
\item{file}{Output path, or \code{""} for standard output. Parent directories are created and existing output files are replaced.}
}
\description{Validates and serializes the plan without executing target code.}
\value{The plan, invisibly.}
\seealso{\code{plan_audit()}, \code{run_audit()}}
