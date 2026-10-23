\name{write_audit}
\alias{write_audit}
\title{Write a Static Audit as JSON}
\usage{
write_audit(audit, file = "")
}
\arguments{
\item{audit}{A result returned by \code{audit_project()}.}
\item{file}{Output path, or \code{""} to write JSON to standard output. Existing output files are replaced.}
}
\description{
Serializes a report with stable array and null representations. Parent
directories are created if necessary. No inspected code is executed.
}
\value{The audit result, invisibly.}
