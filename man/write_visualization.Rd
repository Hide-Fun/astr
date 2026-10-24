\name{write_visualization}
\alias{write_visualization}
\title{Visualize a Saved Runtime Audit as Standalone HTML}
\usage{
write_visualization(audit, file, baseline = NULL, title = NULL)
}
\arguments{
\item{audit}{A runtime audit list returned by \code{run_audit()}, or the path to a saved runtime audit JSON file. Schema versions 0.4.0 and 0.4.1 are supported.}
\item{file}{HTML output path. Parent directories are created and an existing output is replaced. An input audit file cannot be the output.}
\item{baseline}{An optional runtime audit list or JSON path to compare with \code{audit}.}
\item{title}{An optional nonempty title. The default uses the recorded project directory name.}
}
\description{
Builds an interactive, standalone HTML document containing execution results,
observed file dependencies, elapsed times, recorded failure reasons, file
operations, and overwrite evidence. No target code is executed and no recorded
source, output, or log path is read. The original project and execution workspace
need not be available. No JavaScript build tools, network access, or web server
are required to generate or open the document.
}
\details{
Runs below \code{.git}, \code{.worktree}, or \code{.worktrees} at any depth,
and the root \code{.astr} directory, are omitted from display, aggregation, and
baseline comparisons, including when these runs occur in older saved audits.

The dependency view follows successful, counted data reads within the recorded
workspace to their candidate versions and write operations in other runs.
Failed, incomplete, and overlapping write candidates are distinguished from
returned write APIs. All such relationships remain candidates because native
and child-process operations may not have been observed. Self dependencies are
not drawn. External and unresolved operations and graphics-device openings are
available in each run's details; device opening is not counted as a completed
file write.

Comparisons match scripts by relative path, not run IDs. Aggregate comparisons
use the common scripts, while unmatched scripts remain explicit. Source MD5 and
recorded working directory, arguments, and timeout differences are reported;
this does not establish equal input data or complete execution environments.
Unknown elapsed times, excluded scripts, and incomplete runs retain their
recorded meanings. The HTML is a snapshot and does not refresh itself.
}
\value{The absolute output file path, invisibly.}
