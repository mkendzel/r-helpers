# Versioned checkpoints for pipeline objects, each documented by a .md file
# (see checkpoint_meta.R). Saved as .qs2 (qs2 package); older .rds checkpoints still load.
checkpoint_ext <- "\\.(qs2|rds)$"

#' Version numbers saved for a checkpoint
#'
#' Read from the filenames in `dir`, so a moved or deleted version cannot shift
#' the numbering.
#'
#' @param name Checkpoint name; files are named `<name>_vNN.qs2`.
#' @param dir Folder holding the checkpoints.
#' @return Integer vector, ascending; empty when none exist.
#' @export
checkpoint_versions <- function(name, dir = "data/checkpoints") {
  files <- list.files(dir, pattern = paste0("^", name, "_v\\d+", checkpoint_ext))
  if (length(files) == 0) return(integer(0))
  sort(unique(as.integer(sub(paste0("^", name, "_v(\\d+)", checkpoint_ext), "\\1", files))))
}

# File for an existing version, .qs2 first, then .rds
checkpoint_path <- function(name, version, dir = "data/checkpoints") {
  paths <- file.path(dir, sprintf("%s_v%02d.%s", name, version, c("qs2", "rds")))
  paths[file.exists(paths)][1]
}

#' Save a versioned checkpoint
#'
#' Saves `obj` to `<dir>/<name>_vNN.qs2` and writes a `.md` beside it recording
#' what the object contains, when and where it was made, and the code that made
#' it. A failure to write the `.md` gives a warning and never stops the save.
#'
#' @param obj Object to save.
#' @inheritParams checkpoint_versions
#' @param dir Folder to save into; created if missing.
#' @param lines Lines to record in the `.md`, e.g. `"1-30"` or `c(1:30)`.
#' @param script Path to the script to record in the `.md`. With `lines = NULL`
#'   the whole script is recorded; otherwise only the given lines. Without
#'   `script`, lines are read from the script focused in the RStudio/Positron
#'   editor.
#' @param notes Text added to the `.md` under "Key decisions".
#' @param version Version number to save as; `NULL` for one past the highest on
#'   disk.
#' @param overwrite Replace `version` if it already exists.
#' @param nthreads Cores used to compress the file.
#' @return The path of the saved file, invisibly.
#' @export
save_checkpoint <- function(obj, name, dir = "data/checkpoints",
                            lines = NULL, script = NULL, notes = NULL,
                            version = NULL, overwrite = FALSE, nthreads = 8) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)

  existing <- checkpoint_versions(name, dir)

  if (is.null(version)) {
    version <- if (length(existing) == 0) 1L else max(existing) + 1L
  } else {
    version <- as.integer(version)
    if (is.na(version) || version < 1) stop("`version` must be a positive integer")
    if (version %in% existing && !overwrite) {
      stop(name, " v", sprintf("%02d", version), " already exists in ", dir,
           ". Pass overwrite = TRUE to replace it, or leave `version` NULL for v",
           sprintf("%02d", max(existing) + 1L), ".")
    }
  }

  # An overwritten version saved as .rds is removed so only the .qs2 remains
  unlink(file.path(dir, sprintf("%s_v%02d.rds", name, version)))

  path <- file.path(dir, sprintf("%s_v%02d.qs2", name, version))
  qs2::qs_save(obj, path, nthreads = nthreads)

  message("Saved: ", basename(path))

  # Auto-document the checkpoint. Best-effort: never let this break the save.
  tryCatch({
    md_path <- sub(checkpoint_ext, ".md", path)
    prov <- capture_provenance()
    if (!is.null(script)) prov$script <- script
    code <- capture_script_lines(lines, script)
    render_checkpoint_md(md_path, name, version, obj, prov, code, notes)
    message("Documented: ", basename(md_path))
  }, error = function(e) {
    warning("Could not write checkpoint doc for ", basename(path), ": ",
            conditionMessage(e), call. = FALSE)
  })

  invisible(path)
}

#' Load a checkpoint
#'
#' @inheritParams checkpoint_versions
#' @param version `"latest"` or a version number.
#' @param nthreads Cores used to read the file.
#' @return The saved object.
#' @export
load_checkpoint <- function(name, version = "latest", dir = "data/checkpoints",
                            nthreads = 8) {
  existing <- checkpoint_versions(name, dir)

  if (length(existing) == 0) stop("No checkpoints found for: ", name, " in ", dir)

  if (identical(version, "latest")) {
    version <- max(existing)
  } else {
    version <- as.integer(version)
    if (is.na(version)) stop("`version` must be \"latest\" or an integer")
    if (!version %in% existing) {
      stop(name, " v", sprintf("%02d", version), " does not exist in ", dir,
           ". Available: ", paste0("v", sprintf("%02d", existing), collapse = ", "))
    }
  }

  path <- checkpoint_path(name, version, dir)
  message("Loading: ", basename(path))
  if (grepl("\\.qs2$", path)) qs2::qs_read(path, nthreads = nthreads) else readRDS(path)
}

#' List saved checkpoints
#'
#' @param name Checkpoint name; `NULL` lists every checkpoint in `dir`.
#' @inheritParams checkpoint_versions
#' @return A data.frame with one row per file: `file`, `version`, `size_mb`,
#'   `saved`, and `doc` (whether a `.md` exists). `NULL` when there are none.
#' @export
list_checkpoints <- function(name = NULL, dir = "data/checkpoints") {
  pattern <- paste0(if (is.null(name)) "" else paste0("^", name), "_v\\d+", checkpoint_ext)
  files <- sort(list.files(dir, pattern = pattern, full.names = TRUE))

  if (length(files) == 0) {
    message("No checkpoints found")
    return(invisible(NULL))
  }

  info <- file.info(files)
  doc <- file.exists(sub(checkpoint_ext, ".md", files))
  data.frame(
    file    = basename(files),
    version = as.integer(sub(paste0("^.*_v(\\d+)", checkpoint_ext), "\\1", basename(files))),
    size_mb = round(info$size / 1e6, 2),
    saved   = format(info$mtime, "%Y-%m-%d %H:%M"),
    doc     = doc,
    row.names = NULL
  )
}
