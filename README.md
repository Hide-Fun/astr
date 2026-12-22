# astr

**English** | [日本語](README.ja.md)

astr is an R package that helps you see how edits to R scripts affect which files they read and write.
For example, if you change where a script saves a figure, astr can help you find other scripts that write to the new path or still read from the old one.

astr analyzes your code without running the scripts. It reports dependencies between scripts and files in JSON and shows what has changed since you started editing.
Coding agents can use these reports to check for unintended reads and writes after each edit.

## Prerequisites

You need R 4.1 or later and the following packages. Install any missing packages from R.

```r
install.packages(c("jsonlite", "yyjsonr", "stringi", "igraph", "processx", "ps"))
```

## Check what changed after an edit

You can run these commands from the root of this repository without installing astr.
Set `project` to the root directory of the project you want to inspect, then run `index` once before making any edits.

```sh
project="/path/to/your/project"
Rscript --vanilla exec/astr index "$project"
```

astr stores the index and cache in the project's `.astr/` directory.
**Running `index` again resets the baseline to the current state of the project.**
After each save, run the following command to compare your changes against the original baseline.

```sh
Rscript --vanilla exec/astr check "$project" --changed --format compact
```

| Exit code | Default meaning for `check` |
|---|---|
| `0` | No new warnings. |
| `1` | One or more new warnings. |
| `2` | A configuration or tool error prevented the check from completing. |

## Investigate warnings and unresolved paths

Even when `check` returns `0`, astr may be unable to determine some input or output paths from the code alone.
Use `unresolved` to see where these cases occur and why astr classified them as unresolved.

```sh
Rscript --vanilla exec/astr unresolved "$project"

# Find scripts that write or read the figure. Use a path relative to the project root.
Rscript --vanilla exec/astr context path:figures/seasonal.pdf --root "$project"

# Recheck the entire project against the same baseline without using the cache.
Rscript --vanilla exec/astr check "$project" --full --no-cache
```

If you didn't create an index before editing, you can still inspect current dependencies with `Rscript --vanilla exec/astr scan "$project"`.

## Further reading

- [User guide](docs/guide.md) (in Japanese) covers the R API, task-specific constraints, launch conditions, and HTML visualizations.
- [Runtime observation](docs/guide.md#実行計画と実行) (in Japanese) explains how to run the target code in a protected working copy on macOS or Linux.
- [JSON schemas](inst/schema/) define the formats for audit results and configuration files.
- [Design notes](docs/design.md) (in Japanese)
- [License](LICENSE) — A redistribution license has yet to be selected.
