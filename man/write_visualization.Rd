\name{write_visualization}
\alias{write_visualization}
\title{Visualize a Saved Runtime Audit as Standalone HTML}
\usage{
write_visualization(audit, file, baseline = NULL, title = NULL)
}
\arguments{
\item{audit}{A runtime audit list returned by \code{run_audit()}, or the path to a saved runtime audit JSON file. Schema versions 0.4.0, 0.4.1 and 0.4.2 are supported.}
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

The network view places each script and resolved file once, with arrows from
files to scripts for reads and from scripts to files for writes. Repeated
operations share an edge while retaining every observation ID. Failed and
incomplete accesses, unresolved paths, and graphics-device openings are dashed;
opening a device is not counted as a completed file write. Unresolved paths
remain separate nodes. External files and source-code reads are available
through display controls. Isolated scripts remain in the same diagram.

The network supports pan, zoom, search, and script, file, and edge details.
File nodes combine multiple versions; arrows alone do not establish which
writer supplied a read. File details retain recorded version candidates,
including failed, incomplete, and overlapping writes. These are candidates
because native and child-process operations may not have been observed.
Layouts use the existing igraph dependency and are embedded in the HTML.

Comparisons match scripts by relative path, not run IDs. Aggregate comparisons
use the common scripts, while unmatched scripts remain explicit. Source MD5 and
recorded working directory, arguments, and timeout differences are reported;
this does not establish equal input data or complete execution environments.
Unknown elapsed times, excluded scripts, and incomplete runs retain their
recorded meanings. The HTML is a snapshot and does not refresh itself.
}
\value{The absolute output file path, invisibly.}
