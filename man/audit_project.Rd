\name{audit_project}
\alias{audit_project}
\title{Inspect File Input and Output Candidates Without Running Code}
\usage{
audit_project(root = ".", include = character(), exclude = character(),
  max_expansions = 100L)
}
\arguments{
\item{root}{Existing project directory. Relative file arguments in inspected code are tentatively anchored here.}
\item{include}{Additional root-relative script paths, including files without an R extension.}
\item{exclude}{Root-relative files or directory prefixes to exclude. No glob matching is performed.}
\item{max_expansions}{Integer from 1 to 10000. Bounds alternative states, candidate counts, vector sizes, evaluation steps per expression, and the total unrolled loop states per source file. Expression depth is bounded by the smaller of this value and 50. String computations also use a conservative 1 MiB bound.}
}
\description{
Lists R scripts, parses them with source locations, and extracts known file calls
with bounded path expressions. Builds static dependency candidates and findings.
Never executes inspected code or loads target packages.
}
\details{
Discovery includes hidden and archived files with extensions \code{.R} and
\code{.r}, independently of Git ignore rules. Git metadata, \code{.worktree}
and \code{.worktrees} at any depth, and the root \code{.astr} directory are
excluded and reported. These exclusions also apply to execution planning and
workspace copying. Directory symlinks are not
followed. Fixed, in-root source references can add extensionless scripts.

Tracks simple assignments, supported base string functions, correlated branches,
finite for loops, and local path helpers consisting of pure supported expressions.
Unknown calls invalidate tracked values and the working directory. Source files
are inspected separately; their bindings are not imported. Pipes, replacement
assignments, while/repeat loops, partial argument matching, and omitted path
arguments remain unresolved. Function bindings are checked conservatively across
the whole file. Unqualified known calls otherwise assume standard bindings.
Paths anchored to the root are assumptions, not canonical file identities or
evidence of execution. UTF-8 source text is expected. Parsing failures remain
in the report. Candidate paths and unresolved alternatives are both retained.

Dependencies retain every contributing writer and distinguish producer candidates,
existing external inputs, missing inputs, and unknown input states. Existing
realpaths and prospective paths below existing ancestors are matched separately
from unresolved identities. Hard links and case aliases of missing paths are not
unified. Graph metadata is sampled after static analysis, separately from the
initial inventory. No target files or directories are created.

Only potential accesses contribute to dependency findings; inactive, deferred,
and quoted accesses remain in the graph with reasons. Cycles use inter-script
read/write dependencies and source references. Local read/write updates are
reported separately. Repeated visits to one source location are not counted as
multiple writers. Findings are candidates, not observations of execution,
overwrites, file versions, or past provenance.
}
\value{
A list with schema version, configuration, file inventory, script statuses,
input/output candidates, diagnostics, dependency graph, findings, coverage
limitations, and summary counts.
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
