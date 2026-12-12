git_audit_snapshots <- function(root, base, head) {
  git <- function(args) {
    processx::run("git", c("-C", root, args))$stdout
  }
  root <- trimws(git(c("rev-parse", "--show-toplevel")))
  revision <- function(ref) {
    trimws(git(c("rev-parse", "--verify", "--end-of-options", paste0(ref, "^{commit}"))))
  }
  revisions <- c(revision(base), revision(head))

  temporary <- tempfile("astr-git-")
  dir.create(temporary, mode = "0700")
  on.exit(unlink(temporary, recursive = TRUE), add = TRUE)
  # Use the original object store with private, higher-priority attributes.
  # This avoids copying objects or changing the source repository.
  objects <- sub("\n$", "", git(c("rev-parse", "--path-format=absolute", "--git-path", "objects")))
  format <- trimws(git(c("rev-parse", "--show-object-format")))
  private_git <- file.path(temporary, "repo.git")
  processx::run("git", c("init", "--bare", "--template=", paste0("--object-format=", format), private_git))
  dir.create(file.path(private_git, "info"), showWarnings = FALSE)
  writeLines("* -export-ignore -export-subst", file.path(private_git, "info", "attributes"))
  snapshot <- file.path(temporary, "snapshot")
  archive <- file.path(temporary, "tree.tar")
  scan <- function(commit) {
    # Both audits use the same root so checkout location cannot affect file keys.
    unlink(snapshot, recursive = TRUE)
    dir.create(snapshot)
    processx::run(
      "git", c(paste0("--git-dir=", private_git), "archive", "--format=tar",
               paste0("--output=", archive), commit),
      env = c("current", GIT_OBJECT_DIRECTORY = objects)
    )
    utils::untar(archive, exdir = snapshot)
    unlink(archive)
    audit <- audit_project(snapshot)
    inventory <- audit$files
    regular <- vapply(inventory, function(file) file$type == "file", logical(1))
    paths <- vapply(inventory[regular], `[[`, "", "path")
    hashes <- if (length(paths)) stats::setNames(unname(tools::md5sum(file.path(snapshot, paths))), paths)
    hash_for <- function(path) if (path %in% names(hashes)) unname(hashes[[path]])
    audit$files <- lapply(inventory, function(file) {
      file$modified <- NULL
      file$content_hash <- hash_for(file$path)
      file
    })
    audit$graph$files <- lapply(audit$graph$files, function(file) {
      if (identical(file$scope, "inside_root")) {
        file$state$modified <- NULL
        path <- substring(file$match_path, nchar(audit$root) + 2L)
        file$content_hash <- hash_for(path)
      }
      file
    })
    audit
  }
  first <- scan(revisions[[1L]])
  second <- if (identical(revisions[[1L]], revisions[[2L]])) first else scan(revisions[[2L]])
  list(base = first, head = second, patch = function() {
    git(c("diff", "--no-ext-diff", "--no-textconv", "--find-renames", revisions, "--"))
  })
}

git_audit_cli <- function(command, args) {
  if (!length(args) %in% c(3L, 5L) ||
      (length(args) == 5L && args[[4L]] != "--output")) {
    stop("Expected ROOT BASE_REF HEAD_REF [--output FILE] after --git.", call. = FALSE)
  }
  snapshots <- git_audit_snapshots(args[[1L]], args[[2L]], args[[3L]])
  result <- if (command == "diff") {
    diff_audits(snapshots$base, snapshots$head)
  } else {
    patch <- strsplit(snapshots$patch(), "\n", fixed = TRUE)[[1L]]
    impact_audit(snapshots$head, diff = patch, base_audit = snapshots$base)
  }
  write_json_document(result, if (length(args) == 5L) args[[5L]] else "")
  if (identical(result$status, "incompatible")) 2L else 0L
}
