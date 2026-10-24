\name{plan_audit}
\alias{plan_audit}
\title{Create an Explicit Execution Plan Without Running Target Code}
\usage{
plan_audit(root = ".", include = character(), exclude = character(),
  max_expansions = 100L, order = character(), skip = character(),
  settings = list(), timeout = 60,
  rscript = file.path(R.home("bin"), "Rscript"),
  library_paths = .libPaths())
}
\arguments{
\item{root}{Existing project directory.}
\item{include}{Additional root-relative scripts, as for \code{audit_project()}.}
\item{exclude}{Root-relative files or directory prefixes excluded from discovery and the working copy.}
\item{max_expansions}{Static-analysis expansion limit, as for \code{audit_project()}.}
\item{order}{Optional explicit order containing every planned script exactly once.}
\item{skip}{Discovered script paths to mark as explicitly excluded from execution.}
\item{settings}{Named list keyed by script path. Each entry may contain \code{working_directory}, a root-relative directory or \code{"."}, and \code{args}, a character vector.}
\item{timeout}{Positive finite time limit in seconds per process, starting at launch. Cleanup time is included in the reported elapsed time.}
\item{rscript}{Path to the Rscript executable.}
\item{library_paths}{Existing library directories to use in each worker.}
}
\description{
Runs static analysis and builds a serializable plan. Target code is not executed.
}
\details{
Automatic order uses only unconditional top-level operations with one path and
one known producer, with the project root as the initial working directory.
Strongly connected components keep a stable internal order; other ties use
root-relative path order. Unused constraints and their reasons remain in the plan.
Source references alone do not impose producer order. Explicit order takes priority.

Each planned script runs once in a separate Rscript process when \code{run_audit()}
is explicitly called. The launcher uses \code{--vanilla}, closed standard input,
specified libraries, and parsed source expressions in the global environment.
It is not identical to an uninstrumented Rscript invocation. Environment values
are inherited but not recorded wholesale. Runtime currently requires macOS write
restrictions; planning itself does not require a runtime sandbox.
}
\value{An execution plan containing the static audit, execution conditions, ordering evidence, and per-script entries.}
\seealso{\code{write_plan()}, \code{run_audit()}, \code{audit_project()}}
\examples{
root <- tempfile("astr-plan-")
dir.create(root)
writeLines('saveRDS(1, "fit.rds")', file.path(root, "make.R"))
plan <- plan_audit(root)
plan$runs[[1]]$status
unlink(root, recursive = TRUE)
}
