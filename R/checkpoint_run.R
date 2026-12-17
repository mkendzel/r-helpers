# How a save was run: the script that called save_checkpoint(), exact copies of
# the code, the git state, the checkpoints loaded during the run, and the
# end-of-run report of checkpoints saved without notes.

# Session state. Bindings in an environment stay writable after the namespace
# is locked.
checkpoint_state <- new.env(parent = emptyenv())
checkpoint_state$loaded <- list()           # load_checkpoint() calls
checkpoint_state$undocumented <- list()     # saves still waiting for notes
checkpoint_state$scheduled <- character(0)  # runs with an end-of-run report set up
checkpoint_state$runs <- 0L
checkpoint_state$exit_hook <- FALSE

`%||%` <- function(a, b) if (is.null(a)) b else a

# ---- Whole-file runs ---------------------------------------------------------

# Frame numbers of calls that run a whole file: source() (Positron's Run button,
# Rscript -e "source()") and knitr::knit() (R Markdown, Quarto).
run_frames <- function() {
  n <- sys.nframe()
  if (n < 1) return(integer(0))
  knit <- if (isNamespaceLoaded("knitr")) getExportedValue("knitr", "knit")
  which(vapply(seq_len(n), function(i) {
    f <- sys.function(i)
    identical(f, base::source) || (!is.null(knit) && identical(f, knit))
  }, logical(1)))
}

# Id of the whole-file run in progress, stored in its outermost frame so that
# loads and saves made during the same run share it. NA outside such a run.
run_id <- function(frames = run_frames()) {
  if (length(frames) == 0) return(NA_character_)
  env <- sys.frame(min(frames))
  id <- get0(".rhelpers_run", envir = env, inherits = FALSE)
  if (is.null(id)) {
    checkpoint_state$runs <- checkpoint_state$runs + 1L
    id <- paste0("run", checkpoint_state$runs)
    assign(".rhelpers_run", id, envir = env)
  }
  id
}

# ---- The script that called save_checkpoint() --------------------------------

# Returns the script's path and lines, and how it was run.
detect_run <- function(script = NULL) {
  frames <- run_frames()
  inner <- if (length(frames) > 0) max(frames) else NA_integer_
  in_source <- !is.na(inner) && identical(sys.function(inner), base::source)

  mode <- if (in_source) {
    "source()"
  } else if (!is.na(inner)) {
    "knitr"
  } else if (!interactive()) {
    if (!is.null(rscript_file())) "Rscript" else "non-interactive R"
  } else {
    "line by line"
  }

  out <- list(path = NULL, contents = NULL, mode = mode, unsaved = FALSE)
  if (!is.null(script)) {
    out$path <- script
  } else if (in_source) {
    f <- get0("ofile", envir = sys.frame(inner), inherits = FALSE)
    if (is.character(f) && length(f) == 1 && file.exists(f)) out$path <- f
  } else if (!is.na(inner)) {
    out$path <- tryCatch(knitr::current_input(dir = TRUE), error = function(e) NULL)
  } else if (!interactive()) {
    out$path <- rscript_file()
  } else {
    ed <- editor_script()
    if (!is.null(ed)) {
      out$path <- ed$path
      out$contents <- ed$contents
      out$unsaved <- ed$unsaved
    }
  }

  if (!is.null(out$path)) {
    out$path <- normalizePath(out$path, winslash = "/", mustWork = FALSE)
    if (is.null(out$contents) && file.exists(out$path)) {
      out$contents <- readLines(out$path, warn = FALSE, encoding = "UTF-8")
    }
  }
  out
}

# Script run by Rscript, or NULL
rscript_file <- function() {
  arg <- grep("^--file=", commandArgs(trailingOnly = FALSE), value = TRUE)
  if (length(arg) == 0) return(NULL)
  f <- gsub("~+~", " ", sub("^--file=", "", arg[1]), fixed = TRUE)
  if (file.exists(f)) f
}

# Script focused in the RStudio/Positron editor, including unsaved changes
editor_script <- function() {
  if (!requireNamespace("rstudioapi", quietly = TRUE) ||
      !rstudioapi::isAvailable()) return(NULL)
  ctx <- tryCatch(rstudioapi::getSourceEditorContext(), error = function(e) NULL)
  if (is.null(ctx)) return(NULL)

  path <- if (nzchar(ctx$path)) ctx$path
  unsaved <- FALSE
  if (!is.null(path) && file.exists(path)) {
    trim <- function(x) {
      while (length(x) > 0 && !nzchar(x[length(x)])) x <- x[-length(x)]
      x
    }
    disk <- readLines(path, warn = FALSE, encoding = "UTF-8")
    unsaved <- !identical(trim(disk), trim(ctx$contents))
  }
  list(path = path, contents = ctx$contents, unsaved = unsaved)
}

# ---- Code copies ------------------------------------------------------------

# Copies a file into <dir>/_scripts/, named by its content so that each
# distinct version is stored once. Returns the copy's path relative to dir.
copy_code <- function(src, dir, label = basename(src)) {
  hash <- substr(unname(tools::md5sum(src)), 1, 8)
  ext <- tools::file_ext(label)
  rel <- sprintf("_scripts/%s_%s.%s", tools::file_path_sans_ext(label), hash,
                 if (nzchar(ext)) ext else "R")
  dest <- file.path(dir, rel)
  if (!file.exists(dest)) {
    dir.create(dirname(dest), recursive = TRUE, showWarnings = FALSE)
    file.copy(src, dest)
  }
  rel
}

# Copies the script that made the checkpoint, as it ran
copy_run_script <- function(run, dir) {
  if (is.null(run$contents)) return(NULL)
  label <- if (!is.null(run$path)) basename(run$path) else "untitled.R"
  if (!is.null(run$path) && file.exists(run$path) && !isTRUE(run$unsaved)) {
    return(copy_code(run$path, dir, label))
  }
  tmp <- tempfile(fileext = ".R")
  on.exit(unlink(tmp))
  writeLines(enc2utf8(run$contents), tmp, useBytes = TRUE)
  copy_code(tmp, dir, label)
}

# ---- Git --------------------------------------------------------------------

# Output of a git command run in the working directory; NULL if it fails
git_out <- function(args) {
  out <- tryCatch(suppressWarnings(system2("git", args, stdout = TRUE, stderr = FALSE)),
                  error = function(e) NULL)
  if (is.null(out) || !is.null(attr(out, "status"))) return(NULL)
  out
}

# Paths in `git status --porcelain` output, by default leaving out deleted files
parse_porcelain <- function(lines, keep_deleted = FALSE) {
  if (length(lines) == 0) return(character(0))
  status <- substr(lines, 1, 2)
  paths <- sub("^.* -> ", "", substring(lines, 4))
  quoted <- grepl('^".*"$', paths)
  paths[quoted] <- gsub("\\\\(.)", "\\1", substr(paths[quoted], 2, nchar(paths[quoted]) - 1))
  if (keep_deleted) paths else paths[!grepl("D", status)]
}

# Commit, number of uncommitted files, and uncommitted code files (absolute
# paths); NULL outside a git repository
git_state <- function() {
  root <- git_out(c("rev-parse", "--show-toplevel"))
  if (length(root) != 1) return(NULL)
  commit <- git_out(c("rev-parse", "--short", "HEAD"))
  status <- git_out(c("status", "--porcelain", "--untracked-files=all")) %||% character(0)
  abs <- function(p) normalizePath(file.path(root, p), winslash = "/", mustWork = FALSE)
  changed <- abs(parse_porcelain(status, keep_deleted = TRUE))
  code <- abs(parse_porcelain(status))
  code <- code[grepl("\\.(R|r|Rmd|rmd|qmd)$", code) & file.exists(code)]
  list(root = root,
       commit = if (length(commit) == 1) commit else NA_character_,
       changed = changed,
       n_changed = length(changed),
       code = code)
}

# Whether paths lie inside a folder (case-insensitive, for Windows)
in_folder <- function(paths, folder) {
  folder <- tolower(paste0(normalizePath(folder, winslash = "/", mustWork = FALSE), "/"))
  startsWith(tolower(paths), folder)
}

# Path relative to the git root or working directory when inside one
display_path <- function(path, root = NULL) {
  if (is.null(path)) return(NULL)
  p <- normalizePath(path, winslash = "/", mustWork = FALSE)
  for (base in c(root, normalizePath(getwd(), winslash = "/"))) {
    if (startsWith(tolower(p), tolower(paste0(base, "/")))) return(substring(p, nchar(base) + 2))
  }
  p
}

# ---- Inputs -----------------------------------------------------------------

# Called by load_checkpoint()
register_load <- function(name, version, dir) {
  checkpoint_state$loaded[[length(checkpoint_state$loaded) + 1L]] <-
    list(checkpoint = name, version = as.integer(version), dir = dir, run = run_id())
}

# Checkpoints loaded during this run, or this session outside a whole-file run
current_inputs <- function() {
  loads <- checkpoint_state$loaded
  frames <- run_frames()
  if (length(frames) > 0) {
    run <- run_id(frames)
    loads <- Filter(function(x) identical(x$run, run), loads)
  }
  if (length(loads) == 0) return(NULL)
  key <- vapply(loads, function(x) paste(x$dir, x$checkpoint, x$version, sep = "\r"), "")
  lapply(loads[!duplicated(key)], function(x) x[c("checkpoint", "version", "dir")])
}

# ---- Everything recorded about the run ---------------------------------------

save_context <- function(script, dir) {
  run <- detect_run(script)
  git <- git_state()
  ctx <- list(
    mode = run$mode,
    unsaved = run$unsaved,
    contents = run$contents,
    script = display_path(run$path, git$root),
    code_copy = tryCatch(copy_run_script(run, dir), error = function(e) NULL)
  )

  if (!is.null(git)) {
    # Files in the checkpoint folder are outputs, not code, so are not counted
    ctx$git <- list(commit = git$commit,
                    uncommitted_files = sum(!in_folder(git$changed, dir)))
    code <- git$code
    code <- code[!tolower(code) %in% tolower(run$path %||% "")]
    code <- code[!in_folder(code, dir) & !grepl("/_scripts/", code)]
    ctx$uncommitted_copies <- lapply(code, function(f) {
      list(file = display_path(f, git$root), copy = copy_code(f, dir))
    })
  }

  ctx$inputs <- current_inputs()
  ctx$input_scope <- if (length(run_frames()) > 0) "this run" else "this R session"
  ctx
}

# ---- Missing notes ----------------------------------------------------------

# Asks for notes when a save is run line by line in the console
ask_notes <- function(name, version) {
  if (!interactive() || length(run_frames()) > 0) return(NULL)
  ans <- tryCatch(
    readline(sprintf("Notes for %s v%02d (what it is and the choices that made it; Enter to skip): ",
                     name, version)),
    interrupt = function(e) "", error = function(e) "")
  clean_notes(ans)
}

fix_call <- function(name, version, dir) {
  sprintf('annotate_checkpoint("%s", %d%s, notes = "...")', name, as.integer(version),
          if (identical(dir, "data/checkpoints")) "" else sprintf(', dir = "%s"', dir))
}

# Sets up the report for a checkpoint saved without notes: at the end of a
# whole-file run, when R exits for Rscript, or straight away in the console.
flag_undocumented <- function(name, version, dir, script) {
  item <- list(name = name, version = as.integer(version), dir = dir, script = script)
  frames <- run_frames()

  if (length(frames) > 0) {
    run <- run_id(frames)
    item$run <- run
    checkpoint_state$undocumented <- c(checkpoint_state$undocumented, list(item))
    if (!run %in% checkpoint_state$scheduled) {
      checkpoint_state$scheduled <- c(checkpoint_state$scheduled, run)
      report <- as.call(list(function() report_undocumented(run)))
      do.call(base::on.exit, list(report, TRUE, TRUE), envir = sys.frame(min(frames)))
    }
  } else if (!interactive()) {
    item$run <- "session"
    checkpoint_state$undocumented <- c(checkpoint_state$undocumented, list(item))
    if (!checkpoint_state$exit_hook) {
      reg.finalizer(checkpoint_state, function(e) report_at_exit(), onexit = TRUE)
      checkpoint_state$exit_hook <- TRUE
    }
  } else {
    warning(sprintf("%s v%02d was saved without notes and is marked undocumented. Add them with:\n  %s",
                    name, version, fix_call(name, version, dir)), call. = FALSE)
    return(invisible())
  }
  message(sprintf("%s v%02d has no notes. It is marked undocumented and will be listed when the run finishes.",
                  name, version))
}

still_undocumented <- function(item) {
  rec <- read_record(checkpoint_md(item$name, item$version, item$dir))
  is.null(rec) || isTRUE(rec$undocumented)
}

undocumented_message <- function(items) {
  n <- length(items)
  what <- vapply(items, function(x) {
    sprintf("  %s v%02d%s", x$name, x$version,
            if (!is.null(x$script)) paste0("  (", x$script, ")") else "")
  }, "")
  fixes <- vapply(items, function(x) paste0("  ", fix_call(x$name, x$version, x$dir)), "")
  paste(c(
    sprintf("%d checkpoint%s saved without notes and marked undocumented:",
            n, if (n == 1) " was" else "s were"),
    what, "Add notes to each:", fixes,
    "Then add `notes =` to those save_checkpoint() calls so the next run records them."
  ), collapse = "\n")
}

# Runs when a whole-file run finishes, including after an error
report_undocumented <- function(run) {
  mine <- vapply(checkpoint_state$undocumented, function(x) identical(x$run, run), logical(1))
  items <- checkpoint_state$undocumented[mine]
  checkpoint_state$undocumented <- checkpoint_state$undocumented[!mine]
  checkpoint_state$scheduled <- setdiff(checkpoint_state$scheduled, run)
  items <- Filter(still_undocumented, items)
  if (length(items) > 0) stop(undocumented_message(items), call. = FALSE)
}

# Runs when a non-interactive R session exits (Rscript)
report_at_exit <- function() {
  items <- Filter(still_undocumented, checkpoint_state$undocumented)
  checkpoint_state$undocumented <- list()
  if (length(items) == 0) return(invisible())
  message("\nError: ", undocumented_message(items))
  quit(save = "no", status = 1)
}
