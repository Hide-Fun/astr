\name{audit_project}
\alias{audit_project}
\title{Inspect File Input and Output Candidates Without Running Code}
\usage{
audit_project(root = ".", include = character(), exclude = character())
}
\arguments{
\item{root}{Existing project directory. Relative file arguments in inspected code are tentatively anchored here.}
\item{include}{Additional root-relative script paths, including files without an R extension.}
\item{exclude}{Root-relative files or directory prefixes to exclude. No glob matching is performed.}
}
\description{
Lists R scripts, parses them with source locations, and extracts known file calls
with literal paths. Never evaluates inspected code or loads target packages.
}
\details{
Discovery includes hidden and archived files with extensions \code{.R} and
\code{.r}, independently of Git ignore rules. Git metadata and the root
\code{.astr} directory are excluded and reported. Directory symlinks are not
followed. Fixed, in-root source references can add extensionless scripts.

Only explicit literal paths are resolved. Variables, path expressions, pipes,
partial argument matching, and missing path arguments remain unresolved.
Bindings are checked conservatively across the whole file. Unqualified known
calls otherwise assume standard function bindings. Paths anchored to the root
are assumptions, not canonical file identities or evidence of execution.
UTF-8 source text is expected. Parsing failures remain in the report.
}
\value{
A list with schema version, configuration, file inventory, script statuses,
input/output candidates, diagnostics, coverage limitations, and summary counts.
The status \code{completed} describes report production, not analysis completeness.
The schema is distributed at \code{system.file("schema", "audit.schema.json", package = "astr")}.
}
\examples{
root <- tempfile("astr-example-")
dir.create(root)
writeLines('saveRDS(model, "fit.rds")', file.path(root, "fit.R"))
report <- audit_project(root)
report$io[[1]]$path$literal
unlink(root, recursive = TRUE)
}
