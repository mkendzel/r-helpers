# Keeps a pipeline's copies of shared helper files in step with the r-helpers GitHub repo.
# Missing files are downloaded; files that differ from GitHub are replaced after a y/n prompt.
# Each synced file is recorded in <dest>/r-helpers-lock.csv (GitHub file hash, local md5,
# commit, date), so files that match are checked without being downloaded again.

# helpers: file names under R/ in the r-helpers repo, e.g. c("checkpoint.R", "checkpoint_meta.R")
# dest:    folder the files are saved to (the pipeline's R/ folder)
# ask:     prompt before replacing a local file. Non-interactive runs (Rscript) only report
#          available updates. FALSE replaces without asking.
# Files that are downloaded or replaced are sourced into the global environment.
# Set GITHUB_PAT in .Renviron to raise GitHub's limit of 60 checks per hour.
sync_helpers <- function(helpers, dest = "R", repo = "mkendzel/r-helpers",
                         branch = "main", ask = TRUE) {
  lock_path <- file.path(dest, "r-helpers-lock.csv")
  lock <- if (file.exists(lock_path)) {
    utils::read.csv(lock_path, stringsAsFactors = FALSE, colClasses = "character")
  } else {
    data.frame(file = character(), sha = character(), md5 = character(),
               commit = character(), synced = character())
  }

  remote <- tryCatch(.helpers_remote(repo, branch), error = function(e) e)
  if (inherits(remote, "error")) {
    message("r-helpers: could not reach GitHub, using local copies (",
            conditionMessage(remote), ")")
    return(invisible(NULL))
  }

  message("r-helpers: ", repo, "@", substr(remote$commit, 1, 7))
  width <- max(nchar(helpers))
  report <- function(f, status) message(sprintf("  %-*s  %s", width, f, status))

  for (f in helpers) {
    sha <- unname(remote$files[paste0("R/", f)])
    if (is.na(sha)) { report(f, paste("not found in", repo)); next }

    local_path <- file.path(dest, f)
    entry      <- lock[lock$file == f, , drop = FALSE]
    recorded   <- nrow(entry) == 1

    if (!file.exists(local_path)) {
      tmp <- .helpers_download(repo, remote$commit, f)
      lock <- .helpers_install(tmp, local_path, f, sha, remote$commit, lock)
      report(f, "downloaded")
      next
    }

    local_md5 <- .helpers_md5(local_path)
    edited    <- recorded && entry$md5 != local_md5

    if (recorded && entry$sha == sha) {
      report(f, if (edited) "edited locally, kept" else "up to date")
      next
    }

    tmp <- .helpers_download(repo, remote$commit, f)
    if (.helpers_md5(tmp) == local_md5) {
      lock <- .helpers_record(lock, f, sha, local_md5, remote$commit)
      report(f, "up to date")
      next
    }

    declined <- getOption("r_helpers_declined", character(0))
    key      <- paste(f, sha)
    if (key %in% declined) { report(f, "update skipped"); next }

    if (ask && !interactive()) {
      report(f, "update available (run interactively to update)")
      next
    }

    take <- !ask || .helpers_ask(sprintf(
      "r-helpers: %s has an update%s. Download? (y/n) ", f,
      if (edited || !recorded) ", replacing the local copy" else ""
    ))

    if (take) {
      lock <- .helpers_install(tmp, local_path, f, sha, remote$commit, lock)
      report(f, "updated")
    } else {
      options(r_helpers_declined = c(declined, key))
      report(f, "update skipped")
    }
  }

  dir.create(dest, recursive = TRUE, showWarnings = FALSE)
  utils::write.csv(lock, lock_path, row.names = FALSE)
  invisible(lock)
}

# Latest commit on branch and the GitHub hash of every file in it
.helpers_remote <- function(repo, branch) {
  commit <- .helpers_get_json(sprintf("https://api.github.com/repos/%s/commits/%s", repo, branch))
  tree   <- .helpers_get_json(sprintf("https://api.github.com/repos/%s/git/trees/%s?recursive=1",
                                      repo, commit$commit$tree$sha))
  blobs  <- tree$tree[tree$tree$type == "blob", ]
  list(commit = commit$sha, files = stats::setNames(blobs$sha, blobs$path))
}

.helpers_get_json <- function(url) {
  headers <- c(Accept = "application/vnd.github+json")
  pat <- Sys.getenv("GITHUB_PAT")
  if (nzchar(pat)) headers["Authorization"] <- paste("Bearer", pat)

  tmp <- tempfile(fileext = ".json")
  on.exit(unlink(tmp))
  old <- options(timeout = 10)
  on.exit(options(old), add = TRUE)
  suppressWarnings(utils::download.file(url, tmp, method = "libcurl", quiet = TRUE,
                                        mode = "wb", headers = headers))
  jsonlite::fromJSON(tmp)
}

# Downloads one helper at a fixed commit to a temp file
.helpers_download <- function(repo, commit, f) {
  tmp <- tempfile(fileext = ".R")
  old <- options(timeout = 10)
  on.exit(options(old))
  suppressWarnings(utils::download.file(
    sprintf("https://raw.githubusercontent.com/%s/%s/R/%s", repo, commit, f),
    tmp, method = "libcurl", quiet = TRUE, mode = "wb"
  ))
  tmp
}

# Copies a downloaded helper into place, sources it and records it in the lock table
.helpers_install <- function(tmp, local_path, f, sha, commit, lock) {
  dir.create(dirname(local_path), recursive = TRUE, showWarnings = FALSE)
  file.copy(tmp, local_path, overwrite = TRUE)
  source(local_path)
  .helpers_record(lock, f, sha, .helpers_md5(local_path), commit)
}

.helpers_record <- function(lock, f, sha, md5, commit) {
  lock <- lock[lock$file != f, , drop = FALSE]
  lock <- rbind(lock, data.frame(file = f, sha = sha, md5 = md5, commit = commit,
                                 synced = format(Sys.time(), "%Y-%m-%d %H:%M")))
  lock[order(lock$file), , drop = FALSE]
}

# md5 of the file text with LF line endings, so CRLF checkouts match
.helpers_md5 <- function(path) {
  tmp <- tempfile()
  on.exit(unlink(tmp))
  con <- file(tmp, "wb")
  writeLines(readLines(path, warn = FALSE), con, sep = "\n", useBytes = TRUE)
  close(con)
  unname(tools::md5sum(tmp))
}

.helpers_ask <- function(question) {
  tolower(trimws(readline(question))) %in% c("y", "yes")
}
