# Versioned checkpoints for pipeline objects. Each is saved as .qs2 (qs2
# package) with a .md record beside it (see checkpoint_record.R); older .rds
# checkpoints still load.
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

# Turns "latest" or a number into a version that exists
resolve_version <- function(name, version, dir) {
  existing <- checkpoint_versions(name, dir)
  if (length(existing) == 0) stop("No checkpoints found for: ", name, " in ", dir, call. = FALSE)
  if (identical(version, "latest")) return(max(existing))
  v <- suppressWarnings(as.integer(version))
  if (length(v) != 1 || is.na(v)) stop("`version` must be \"latest\" or an integer", call. = FALSE)
  if (!v %in% existing) {
    stop(name, " v", sprintf("%02d", v), " does not exist in ", dir,
         ". Available: ", paste0("v", sprintf("%02d", existing), collapse = ", "), call. = FALSE)
  }
  v
}

#' Save a versioned checkpoint
#'
#' Saves `obj` to `<dir>/<name>_vNN.qs2` and writes a `.md` record beside it,
#' so that anyone, years later, can see what the checkpoint is, how it was
#' made, and how it differs from its other versions. A failure to write the
#' record gives a warning and never stops the save.
#'
#' Everything in the record except `notes` is collected automatically:
#' * the script that called `save_checkpoint()`, found automatically, with an
#'   exact copy kept in `<dir>/_scripts/` (one copy per distinct version of the
#'   script), plus copies of any uncommitted `.R` files in the git repository;
#' * the checkpoints read with [load_checkpoint()] during the run (its inputs);
#' * a summary of the object, and for Seurat objects the settings of each step
#'   recorded in it;
#' * the git commit, R version and package versions.
#'
#' From the second version on, the record lists what changed since the
#' previous version: the object summary, Seurat step settings, inputs, script
#' lines (as a diff) and package versions.
#'
#' @section Missing notes:
#' The object is always saved first, so no work is lost. Then:
#' * Run line by line in the console: you are asked for the notes.
#' * Run as a whole script (Positron's Run button, `source()`, Rscript,
#'   knitr): the run carries on. When it finishes, an error lists every
#'   checkpoint saved without notes and the [annotate_checkpoint()] call that
#'   adds them; Rscript exits with status 1.
#'
#' @param obj Object to save.
#' @inheritParams checkpoint_versions
#' @param dir Folder to save into; created if missing.
#' @param lines Lines of the script to show in the record, e.g. `"1-30"` or
#'   `c(1:30)`. Optional: the whole script is always copied.
#' @param script Path of the script that made `obj`. Optional: found
#'   automatically.
#' @param notes Required. What this checkpoint is and the choices that made it,
#'   e.g. `"Merged Seurat after QC: nFeature > 200, percent.mt < 10"`. On later
#'   versions, add why it changed. Written as Markdown; each element of a
#'   character vector becomes a paragraph.
#' @param version Version number to save as; `NULL` for one past the highest on
#'   disk.
#' @param overwrite Replace `version` if it already exists.
#' @param nthreads Cores used to compress the file.
#' @return The path of the saved file, invisibly.
#' @examples
#' \dontrun{
#' save_checkpoint(seu, "seurat_qc",
#'   notes = "Merged Seurat after QC: nFeature > 200, percent.mt < 10")
#' }
#' @export
save_checkpoint <- function(obj, name, dir = "data/checkpoints",
                            lines = NULL, script = NULL, notes,
                            version = NULL, overwrite = FALSE, nthreads = 8) {
  has_notes <- !missing(notes)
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

  # Everything below is best-effort: the object is already on disk.
  md_path <- checkpoint_md(name, version, dir)

  notes <- tryCatch(if (has_notes) clean_notes(notes), error = function(e) {
    warning("`notes` could not be evaluated: ", conditionMessage(e), call. = FALSE)
    NULL
  })

  ctx <- tryCatch(save_context(script, dir), error = function(e) {
    warning("Could not collect run details for ", basename(md_path), ": ",
            conditionMessage(e), call. = FALSE)
    NULL
  })

  if (is.null(notes)) notes <- ask_notes(name, version)

  tryCatch({
    write_record(md_path, obj, name, version, dir, notes, ctx, lines, path)
    message("Documented: ", basename(md_path))
  }, error = function(e) {
    warning("Could not write checkpoint record for ", basename(path), ": ",
            conditionMessage(e), call. = FALSE)
  })

  if (is.null(notes)) flag_undocumented(name, version, dir, ctx$script)

  invisible(path)
}

#' Load a checkpoint
#'
#' The checkpoint is recorded as an input of any checkpoint saved later in the
#' same run.
#'
#' To recreate an older checkpoint with the input versions it was made from,
#' pin them: with `options(rhelpers.pin = list(seurat_qc = 2))`,
#' `load_checkpoint("seurat_qc")` loads v02 instead of the latest version.
#' [checkpoint_recipe()] prints the pins for a checkpoint.
#'
#' @inheritParams checkpoint_versions
#' @param version `"latest"` or a version number.
#' @param nthreads Cores used to read the file.
#' @return The saved object.
#' @export
load_checkpoint <- function(name, version = "latest", dir = "data/checkpoints",
                            nthreads = 8) {
  pin <- getOption("rhelpers.pin")[[name]]
  if (identical(version, "latest") && !is.null(pin)) {
    version <- pin
    message("Pinned by options(rhelpers.pin): ", name, " v", sprintf("%02d", as.integer(pin)))
  }
  version <- resolve_version(name, version, dir)

  path <- checkpoint_path(name, version, dir)
  preview <- notes_preview(checkpoint_md(name, version, dir))
  message("Loading: ", basename(path),
          if (!is.na(preview) && nzchar(preview)) paste0(" (", preview, ")"))
  obj <- if (grepl("\\.qs2$", path)) qs2::qs_read(path, nthreads = nthreads) else readRDS(path)
  tryCatch(register_load(name, version, dir), error = function(e) NULL)
  obj
}

# First line of a checkpoint's notes, shortened; "(undocumented)" when it has
# none, NA when there is no record
notes_preview <- function(md, width = 70) {
  if (!file.exists(md)) return(NA_character_)
  rec <- read_record(md)
  txt <- if (!is.null(rec)) {
    if (isTRUE(rec$undocumented)) return("(undocumented)")
    rec$notes
  } else {
    old <- grep("^- Notes: ", readLines(md, warn = FALSE, encoding = "UTF-8"), value = TRUE)
    if (length(old) > 0) sub("^- Notes: ", "", old[1])
  }
  if (is.null(txt) || !nzchar(txt)) return("")
  txt <- gsub("\\s+", " ", txt)
  if (nchar(txt) > width) paste0(substr(txt, 1, width - 3), "...") else txt
}

#' List saved checkpoints
#'
#' @param name Checkpoint name; `NULL` lists every checkpoint in `dir`.
#' @inheritParams checkpoint_versions
#' @return A data.frame with one row per file: `file`, `version`, `size_mb`,
#'   `saved`, `doc` (whether a `.md` exists) and `notes` (the start of the
#'   notes, or `"(undocumented)"`). `NULL` when there are none.
#' @export
list_checkpoints <- function(name = NULL, dir = "data/checkpoints") {
  pattern <- paste0(if (is.null(name)) "" else paste0("^", name), "_v\\d+", checkpoint_ext)
  files <- sort(list.files(dir, pattern = pattern, full.names = TRUE))

  if (length(files) == 0) {
    message("No checkpoints found")
    return(invisible(NULL))
  }

  info <- file.info(files)
  md <- sub(checkpoint_ext, ".md", files)
  data.frame(
    file    = basename(files),
    version = as.integer(sub(paste0("^.*_v(\\d+)", checkpoint_ext), "\\1", basename(files))),
    size_mb = round(info$size / 1e6, 2),
    saved   = format(info$mtime, "%Y-%m-%d %H:%M"),
    doc     = file.exists(md),
    notes   = vapply(md, notes_preview, character(1), USE.NAMES = FALSE),
    row.names = NULL
  )
}

#' Add or replace a checkpoint's notes
#'
#' Updates the `.md` record without re-saving the object: use it for a
#' checkpoint saved without notes, or to correct them.
#'
#' @inheritParams load_checkpoint
#' @param version Version number, or `"latest"`.
#' @param notes What this checkpoint is and the choices that made it; on later
#'   versions, also why it changed.
#' @return The path of the `.md`, invisibly.
#' @examples
#' \dontrun{
#' annotate_checkpoint("seurat_qc", 2,
#'   notes = "Merged Seurat after QC: percent.mt < 10 (was 20; v01 kept stressed cells)")
#' }
#' @export
annotate_checkpoint <- function(name, version, notes, dir = "data/checkpoints") {
  if (missing(notes)) stop("`notes` is required", call. = FALSE)
  notes <- clean_notes(notes)
  if (is.null(notes)) stop("`notes` is empty", call. = FALSE)
  version <- resolve_version(name, version, dir)
  md <- checkpoint_md(name, version, dir)
  if (!file.exists(md)) stop("No record for ", name, " v", sprintf("%02d", version), ": ", md, call. = FALSE)

  lines <- readLines(md, warn = FALSE, encoding = "UTF-8")
  text <- paste(notes, collapse = "\n\n")
  note_lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  rec <- read_record(md)

  if (!is.null(rec)) {
    rec$notes <- text
    rec$undocumented <- NULL
    body <- lines[(record_end(lines) + 1):length(lines)]
    while (length(body) > 0 && !nzchar(body[1])) body <- body[-1]
    start <- which(body == "<!-- notes -->")[1]
    end <- which(body == "<!-- /notes -->")[1]
    body <- if (!is.na(start) && !is.na(end) && end > start) {
      c(body[seq_len(start)], note_lines, body[end:length(body)])
    } else {
      c(body[1], "", "<!-- notes -->", note_lines, "<!-- /notes -->", body[-1])
    }
    write_md(md, rec, body)
  } else {
    # Record written before rhelpers 0.2.0: add the notes under the title
    title <- grep("^# ", lines)[1]
    if (is.na(title)) title <- 0L
    lines <- append(lines, c("", "## Notes", "", note_lines), after = title)
    writeLines(enc2utf8(lines), md, useBytes = TRUE)
  }

  same <- function(x) {
    identical(x$name, name) && identical(as.integer(x$version), version) &&
      identical(normalizePath(x$dir, mustWork = FALSE), normalizePath(dir, mustWork = FALSE))
  }
  checkpoint_state$undocumented <- Filter(Negate(same), checkpoint_state$undocumented)

  message("Notes added to ", basename(md))
  invisible(md)
}

#' How to recreate a checkpoint
#'
#' Prints what made a checkpoint version: the exact copy of its script, the
#' input checkpoint versions, uncommitted files that were copied, the git
#' commit, and packages whose installed version now differs. Then the commands
#' to rerun the copy with those input versions pinned.
#'
#' @inheritParams annotate_checkpoint
#' @return The record's header as a list, invisibly.
#' @examples
#' \dontrun{
#' checkpoint_recipe("seurat_qc", 2)
#' }
#' @export
checkpoint_recipe <- function(name, version = "latest", dir = "data/checkpoints") {
  version <- resolve_version(name, version, dir)
  md <- checkpoint_md(name, version, dir)
  rec <- read_record(md)
  if (is.null(rec)) {
    stop(name, " v", sprintf("%02d", version), " was saved by an older rhelpers without a ",
         "machine-readable record. See ", md, call. = FALSE)
  }

  out <- sprintf("%s v%02d, saved %s by %s", name, version, rec$saved, rec$by)
  if (!is.null(rec$notes)) {
    n <- gsub("\\s+", " ", rec$notes)
    out <- c(out, paste0("Notes: ", if (nchar(n) > 300) paste0(substr(n, 1, 297), "...") else n))
  }
  out <- c(out, "")

  copy <- if (!is.null(rec$code_copy)) file.path(dir, rec$code_copy)
  out <- c(out, if (!is.null(copy)) {
    c(paste0("Code:      ", copy),
      sprintf("           exact copy of %s, run with %s", rec$script %||% "an unsaved editor tab", rec$run_mode))
  } else {
    "Code:      not recorded"
  })

  inputs <- rec$inputs %||% list()
  out <- c(out, if (length(inputs) > 0) {
    paste0(c("Inputs:    ", rep("           ", length(inputs) - 1)),
           vapply(inputs, function(i) sprintf("%s v%02d (%s)", i$checkpoint, as.integer(i$version), i$dir), ""))
  } else {
    "Inputs:    none recorded"
  })

  if (length(rec$uncommitted_copies) > 0) {
    out <- c(out, "Uncommitted code at the time, copied (use in place of the repo's versions):",
             vapply(rec$uncommitted_copies, function(u) sprintf("           %s -> %s", u$file, file.path(dir, u$copy)), ""))
  }
  if (!is.null(rec$git)) {
    out <- c(out, sprintf("Git:       %s (%d uncommitted file%s)", rec$git$commit,
                          as.integer(rec$git$uncommitted_files), if (rec$git$uncommitted_files == 1) "" else "s"))
  }

  now_r <- short_r(R.version.string)
  out <- c(out, sprintf("R:         %s%s", short_r(rec$r_version),
                        if (identical(short_r(rec$r_version), now_r)) ", as now" else paste0(" (this session: ", now_r, ")")))
  recorded <- recorded_packages(md)
  if (length(recorded) > 0) {
    installed <- vapply(names(recorded), function(p) {
      tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_)
    }, "")
    differ <- is.na(installed) | installed != recorded
    out <- c(out, if (any(differ)) {
      paste0("Packages:  differ from what is installed now: ",
             paste(sprintf("%s %s (%s)", names(recorded)[differ], recorded[differ],
                           ifelse(is.na(installed[differ]), "not installed", paste("installed:", installed[differ]))),
                   collapse = ", "))
    } else {
      sprintf("Packages:  all %d recorded versions match what is installed now", length(recorded))
    })
  }

  if (!is.null(copy)) {
    pins <- if (length(inputs) > 0) {
      sprintf("options(rhelpers.pin = list(%s))",
              paste(vapply(inputs, function(i) {
                key <- if (identical(make.names(i$checkpoint), i$checkpoint)) i$checkpoint else paste0("`", i$checkpoint, "`")
                sprintf("%s = %d", key, as.integer(i$version))
              }, ""),
                    collapse = ", "))
    }
    out <- c(out, "", "To rerun it with the same input versions:",
             paste0("  ", c(pins, sprintf('source("%s")', copy), if (!is.null(pins)) "options(rhelpers.pin = NULL)")),
             sprintf("This saves a new version of %s; compare it with v%02d.", name, version))
  }

  cat(out, sep = "\n")
  invisible(rec)
}
