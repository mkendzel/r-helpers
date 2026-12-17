# The .md record written beside each checkpoint. A YAML header holds the facts
# in a form code can read back: to list what changed from the previous
# version, and for checkpoint_recipe() and list_checkpoints(). The Markdown
# body below it is for people.

arrow <- " \u2192 "

record_fields <- c(
  "checkpoint", "version", "saved", "by", "notes", "undocumented",
  "file", "size_mb", "object", "seurat_steps", "script", "code_copy",
  "run_mode", "unsaved_editor_changes", "inputs", "input_scope",
  "uncommitted_copies", "git", "r_version", "platform", "key_packages"
)

checkpoint_md <- function(name, version, dir) {
  file.path(dir, sprintf("%s_v%02d.md", name, as.integer(version)))
}

drop_null <- function(x) x[!vapply(x, is.null, logical(1))]

order_record <- function(rec) {
  rec <- drop_null(rec)
  rec[c(intersect(record_fields, names(rec)), setdiff(names(rec), record_fields))]
}

# Trims notes to non-empty text; NULL when nothing is left
clean_notes <- function(notes) {
  if (is.null(notes)) return(NULL)
  notes <- trimws(as.character(unlist(notes)))
  notes <- notes[!is.na(notes) & nzchar(notes)]
  if (length(notes) == 0) NULL else notes
}

# ---- Reading and writing -----------------------------------------------------

# Line of the YAML header's closing ---, or NA when there is no header
record_end <- function(lines) {
  if (length(lines) < 3 || lines[1] != "---") return(NA_integer_)
  end <- which(lines[-1] == "---")[1] + 1L
  if (is.na(end)) NA_integer_ else end
}

# The YAML header as a list; NULL for records written before rhelpers 0.2.0
read_record <- function(md) {
  if (!file.exists(md)) return(NULL)
  lines <- readLines(md, warn = FALSE, encoding = "UTF-8")
  end <- record_end(lines)
  if (is.na(end)) return(NULL)
  tryCatch(yaml::yaml.load(paste(lines[2:(end - 1)], collapse = "\n")),
           error = function(e) NULL)
}

write_md <- function(path, rec, body) {
  yml <- sub("\n$", "", yaml::as.yaml(order_record(rec)))
  writeLines(enc2utf8(c("---", yml, "---", "", body)), path, useBytes = TRUE)
}

# ---- Building the record -----------------------------------------------------

write_record <- function(md_path, obj, name, version, dir, notes, ctx, lines, path) {
  prov <- basic_provenance()
  pkgs <- loaded_packages()
  key <- pkgs[names(pkgs) %in% checkpoint_key_pkgs]

  rec <- list(
    checkpoint = name,
    version = as.integer(version),
    saved = prov$timestamp,
    by = paste(prov$user, "@", prov$host),
    notes = if (!is.null(notes)) paste(notes, collapse = "\n\n"),
    undocumented = if (is.null(notes)) TRUE,
    file = basename(path),
    size_mb = round(file.size(path) / 1e6, 2),
    object = object_summary(obj),
    seurat_steps = seurat_steps(obj),
    script = ctx$script,
    code_copy = ctx$code_copy,
    run_mode = ctx$mode,
    unsaved_editor_changes = if (isTRUE(ctx$unsaved)) TRUE,
    inputs = ctx$inputs,
    input_scope = if (length(ctx$inputs) > 0) ctx$input_scope,
    uncommitted_copies = if (length(ctx$uncommitted_copies) > 0) ctx$uncommitted_copies,
    git = ctx$git,
    r_version = prov$r_version,
    platform = prov$platform,
    key_packages = if (length(key) > 0) as.list(key)
  )
  rec <- order_record(rec)

  earlier <- checkpoint_versions(name, dir)
  earlier <- earlier[earlier < version]
  prev_version <- if (length(earlier) > 0) max(earlier) else NA_integer_
  prev <- if (!is.na(prev_version)) read_record(checkpoint_md(name, prev_version, dir))

  body <- c(
    sprintf("# %s v%02d", name, as.integer(version)), "",
    "<!-- notes -->", notes_lines(rec, dir), "<!-- /notes -->", "",
    sprintf("Saved %s by %s. %s in memory; %s on disk.",
            rec$saved, rec$by, object_headline(obj),
            format(structure(file.size(path), class = "object_size"), units = "auto", standard = "SI")), "",
    changes_section(rec, prev_version, prev, dir), "",
    recreate_section(rec, dir), "",
    "## Object", "", paste0("- ", describe_object(obj)), "",
    code_section(ctx, lines),
    packages_section(pkgs)
  )
  write_md(md_path, rec, body)
}

notes_lines <- function(rec, dir) {
  if (isTRUE(rec$undocumented)) {
    return(c("**Undocumented:** saved without notes. Add them with", "",
             paste0("`", fix_call(rec$checkpoint, rec$version, dir), "`")))
  }
  strsplit(rec$notes, "\n", fixed = TRUE)[[1]]
}

load_call <- function(input) {
  sprintf('load_checkpoint("%s", version = %d%s)', input$checkpoint, as.integer(input$version),
          if (identical(input$dir, "data/checkpoints")) "" else sprintf(', dir = "%s"', input$dir))
}

short_r <- function(x) if (is.null(x)) NULL else sub("^R version ([0-9.]+).*$", "\\1", x)

recreate_section <- function(rec, dir) {
  out <- c("## Recreate", "")

  if (!is.null(rec$code_copy)) {
    out <- c(out, sprintf("- Code: `%s`, an exact copy of `%s` as it ran (%s)",
                          rec$code_copy, rec$script %||% "an unsaved editor tab", rec$run_mode))
    if (identical(rec$run_mode, "line by line")) {
      out <- c(out, "  - Saved from a line-by-line run: this is the script as it was at the save, which can differ from what was run.")
    }
    if (isTRUE(rec$unsaved_editor_changes)) {
      out <- c(out, "  - Includes editor changes that had not been saved to disk.")
    }
  } else {
    out <- c(out, "- Code: the script could not be found. Pass `script =` to save_checkpoint() to record it.")
  }

  if (length(rec$inputs) > 0) {
    out <- c(out, sprintf("- Inputs, the checkpoints loaded in %s:", rec$input_scope),
             vapply(rec$inputs, function(i) sprintf("  - `%s`", load_call(i)), ""))
  } else {
    out <- c(out, "- Inputs: no checkpoints were loaded with load_checkpoint().")
  }

  if (length(rec$uncommitted_copies) > 0) {
    out <- c(out, "- Uncommitted code files, copied:",
             vapply(rec$uncommitted_copies, function(u) {
               sprintf("  - `%s`%s`%s`", u$file, arrow, u$copy)
             }, ""))
  }

  out <- c(out, if (!is.null(rec$git)) {
    n <- rec$git$uncommitted_files
    sprintf("- Git commit: %s (%s)", rec$git$commit,
            if (n == 0) "no uncommitted changes" else sprintf("%d uncommitted file%s", n, if (n == 1) "" else "s"))
  } else {
    "- Git: not a git repository"
  })

  key <- unlist(rec$key_packages)
  out <- c(out, sprintf("- R %s%s", short_r(rec$r_version),
                        if (length(key) > 0) paste0("; ", paste(names(key), key, collapse = ", ")) else ""))
  c(out, sprintf('- `checkpoint_recipe("%s", %d%s)` prints the steps to rerun it with these input versions.',
                 rec$checkpoint, rec$version,
                 if (identical(dir, "data/checkpoints")) "" else sprintf(', dir = "%s"', dir)))
}

code_section <- function(ctx, lines) {
  if (is.null(lines) || is.null(ctx$contents)) return(character(0))
  idx <- tryCatch(parse_line_ranges(lines), error = function(e) integer(0))
  idx <- sort(unique(idx[idx >= 1 & idx <= length(ctx$contents)]))
  if (length(idx) == 0) return(character(0))
  c(sprintf("## Code (lines %s)", .format_line_spec(idx)), "", "```r", ctx$contents[idx], "```", "")
}

packages_section <- function(pkgs) {
  if (length(pkgs) == 0) return(character(0))
  c("## Session packages", "",
    sprintf("<details><summary>%d packages loaded when saved</summary>", length(pkgs)), "",
    "```", paste(names(pkgs), pkgs), "```", "", "</details>")
}

# Package versions listed in a record's "Session packages" section
recorded_packages <- function(md) {
  lines <- readLines(md, warn = FALSE, encoding = "UTF-8")
  start <- which(lines == "## Session packages")[1]
  if (is.na(start)) return(character(0))
  hits <- regmatches(lines[start:length(lines)],
                     regexec("^([A-Za-z][A-Za-z0-9.]*) ([0-9][0-9.-]*)$", lines[start:length(lines)]))
  hits <- Filter(function(h) length(h) == 3, hits)
  versions <- vapply(hits, `[`, "", 3)
  names(versions) <- vapply(hits, `[`, "", 2)
  versions
}

# ---- What changed since the previous version --------------------------------

changes_section <- function(rec, prev_version, prev, dir) {
  if (is.na(prev_version)) {
    return(c("## Changes", "", "Original version: no earlier version of this checkpoint."))
  }
  head <- c(sprintf("## Changes since v%02d", prev_version), "")
  if (is.null(prev)) {
    return(c(head, sprintf(
      "v%02d was saved by an older rhelpers without a machine-readable record, so changes can't be listed. Compare with `%s_v%02d.md`.",
      prev_version, rec$checkpoint, prev_version)))
  }
  c(head, changes_since(prev, rec, dir))
}

changes_since <- function(prev, cur, dir) {
  script <- diff_script(prev, cur, dir)
  inputs <- diff_inputs(prev$inputs, cur$inputs)
  changed <- c(
    diff_object(prev$object, cur$object),
    diff_steps(prev$seurat_steps, cur$seurat_steps),
    inputs$changed,
    script$changed,
    diff_value("Git commit", prev$git$commit, cur$git$commit),
    diff_value("R", short_r(prev$r_version), short_r(cur$r_version)),
    diff_packages(prev$key_packages, cur$key_packages)
  )
  if (length(changed) == 0) {
    changed <- "- No differences found in the object summary, Seurat steps, script, inputs or packages."
  }
  c(changed, script$same, inputs$same)
}

fmt_num <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)

fmt_val <- function(x) {
  if (is.null(x) || length(x) == 0) return("none")
  if (is.numeric(x)) return(fmt_num(x))
  paste(as.character(x), collapse = ", ")
}

same_value <- function(a, b) identical(as.character(unlist(a)), as.character(unlist(b)))

diff_value <- function(label, a, b) {
  if ((is.null(a) && is.null(b)) || same_value(a, b)) return(character(0))
  sprintf("- %s: %s%s%s", label, fmt_val(a), arrow, fmt_val(b))
}

trunc_items <- function(x, n = 8) {
  if (length(x) <= n) return(paste(x, collapse = ", "))
  sprintf("%s and %d more", paste(x[seq_len(n)], collapse = ", "), length(x) - n)
}

object_labels <- c(
  class = "Object class", features = "Features", cells = "Cells", rows = "Rows",
  columns = "Columns", genes = "Genes", samples = "Samples", elements = "Elements",
  length = "Length", assays = "Assays", default_assay = "Default assay",
  reductions = "Reductions", metadata_columns = "Metadata columns",
  column_names = "Column names", element_names = "Element names",
  design = "Design", conditions = "Conditions", identities = "Identity classes"
)

diff_object <- function(a, b) {
  out <- character(0)
  for (k in union(names(a), names(b))) {
    x <- a[[k]]
    y <- b[[k]]
    if (k == "cells_per_group") {
      for (g in union(names(x), names(y))) out <- c(out, diff_counts(paste("Cells per", g), x[[g]], y[[g]]))
      next
    }
    if (k == "element_sizes") {
      out <- c(out, diff_counts("Element sizes", x, y))
      next
    }
    if (same_value(x, y)) next
    label <- if (k %in% names(object_labels)) object_labels[[k]] else k
    if (length(x) <= 1 && length(y) <= 1) {
      line <- sprintf("- %s: %s%s%s", label, fmt_val(x), arrow, fmt_val(y))
      if (is.numeric(x) && is.numeric(y) && length(x) == 1 && length(y) == 1) {
        d <- y - x
        line <- sprintf("%s (%s%s)", line, if (d > 0) "+" else "-", fmt_num(abs(d)))
      }
      out <- c(out, line)
    } else {
      added <- setdiff(as.character(y), as.character(x))
      removed <- setdiff(as.character(x), as.character(y))
      parts <- c(if (length(added) > 0) paste("added", trunc_items(added)),
                 if (length(removed) > 0) paste("removed", trunc_items(removed)))
      if (length(parts) == 0) parts <- "reordered"
      out <- c(out, sprintf("- %s: %s", label, paste(parts, collapse = "; ")))
    }
  }
  out
}

# Named counts, such as cells per sample
diff_counts <- function(label, a, b) {
  a <- unlist(a)
  b <- unlist(b)
  parts <- character(0)
  for (l in union(names(a), names(b))) {
    x <- if (l %in% names(a)) a[[l]] else NA
    y <- if (l %in% names(b)) b[[l]] else NA
    if (is.na(x)) {
      parts <- c(parts, sprintf("%s added (%s)", l, fmt_num(y)))
    } else if (is.na(y)) {
      parts <- c(parts, sprintf("%s removed", l))
    } else if (x != y) {
      parts <- c(parts, sprintf("%s: %s%s%s", l, fmt_num(x), arrow, fmt_num(y)))
    }
  }
  if (length(parts) == 0) return(character(0))
  sprintf("- %s: %s", label, trunc_items(parts, 6))
}

step_args <- function(params) {
  params <- params[setdiff(names(params), "verbose")]
  if (length(params) == 0) return("")
  sprintf(" (%s)", paste(names(params), vapply(params, fmt_val, ""), sep = " = ", collapse = ", "))
}

diff_steps <- function(a, b) {
  out <- character(0)
  for (s in setdiff(names(b), names(a))) out <- c(out, sprintf("- Seurat step added: %s%s", s, step_args(b[[s]])))
  for (s in setdiff(names(a), names(b))) out <- c(out, sprintf("- Seurat step removed: %s", s))
  for (s in intersect(names(a), names(b))) {
    pa <- a[[s]]
    pb <- b[[s]]
    changed <- character(0)
    for (k in union(names(pa), names(pb))) {
      if (!same_value(pa[[k]], pb[[k]])) {
        changed <- c(changed, sprintf("%s %s%s%s", k, fmt_val(pa[[k]]), arrow, fmt_val(pb[[k]])))
      }
    }
    if (length(changed) > 0) out <- c(out, sprintf("- Seurat step %s: %s", s, paste(changed, collapse = "; ")))
  }
  out
}

diff_inputs <- function(a, b) {
  label <- function(x) vapply(x, function(i) sprintf("%s v%02d", i$checkpoint, as.integer(i$version)), "")
  x <- sort(label(a %||% list()))
  y <- sort(label(b %||% list()))
  if (identical(x, y)) {
    return(list(changed = character(0),
                same = if (length(y) > 0) sprintf("- Inputs: unchanged (%s)", paste(y, collapse = ", "))))
  }
  list(changed = sprintf("- Inputs: %s%s%s",
                         if (length(x) > 0) paste(x, collapse = ", ") else "none", arrow,
                         if (length(y) > 0) paste(y, collapse = ", ") else "none"),
       same = character(0))
}

diff_script <- function(prev, cur, dir) {
  a <- prev$code_copy
  b <- cur$code_copy
  none <- list(changed = character(0), same = character(0))
  if (is.null(a) && is.null(b)) return(none)
  if (is.null(a) || is.null(b)) {
    return(list(changed = sprintf("- Script: %s", if (is.null(a)) "not recorded for the previous version" else "not recorded for this version"),
                same = character(0)))
  }
  if (!identical(prev$script, cur$script)) {
    return(list(changed = sprintf("- Script: the previous version was made by `%s`, this one by `%s`", prev$script, cur$script),
                same = character(0)))
  }
  if (identical(a, b)) return(list(changed = character(0), same = "- Script: unchanged"))

  d <- script_diff(file.path(dir, a), file.path(dir, b))
  if (is.null(d)) {
    return(list(changed = sprintf("- Script: changed; compare `%s` with `%s`", a, b), same = character(0)))
  }
  if (length(d) == 0) return(list(changed = character(0), same = "- Script: unchanged apart from line endings"))

  body <- d[!startsWith(d, "@@")]
  added <- sum(startsWith(body, "+"))
  removed <- sum(startsWith(body, "-"))
  shown <- utils::head(d, 60)
  list(changed = c(
    sprintf("- Script: %d line%s removed, %d added", removed, if (removed == 1) "" else "s", added), "",
    "```diff", shown, "```",
    if (length(d) > length(shown)) sprintf("Diff cut at 60 lines; compare `%s` with `%s`.", a, b)
  ), same = character(0))
}

# Unified diff hunks between two files; NULL when git is unavailable
script_diff <- function(a, b) {
  out <- tryCatch(suppressWarnings(system2(
    "git", c("diff", "--no-index", "--no-color", "--unified=1", "--ignore-cr-at-eol", "--",
             shQuote(a), shQuote(b)),
    stdout = TRUE, stderr = FALSE)), error = function(e) NULL)
  if (is.null(out)) return(NULL)
  status <- attr(out, "status")
  if (!is.null(status) && status > 1) return(NULL)
  start <- which(startsWith(out, "@@"))[1]
  if (is.na(start)) return(character(0))
  sub("\r$", "", out[start:length(out)])
}

diff_packages <- function(a, b) {
  a <- unlist(a)
  b <- unlist(b)
  parts <- character(0)
  for (p in union(names(a), names(b))) {
    x <- if (p %in% names(a)) a[[p]] else NA
    y <- if (p %in% names(b)) b[[p]] else NA
    if (is.na(x)) parts <- c(parts, sprintf("%s %s (newly loaded)", p, y))
    else if (is.na(y)) parts <- c(parts, sprintf("%s (no longer loaded)", p))
    else if (x != y) parts <- c(parts, sprintf("%s %s%s%s", p, x, arrow, y))
  }
  if (length(parts) == 0) character(0) else sprintf("- Key packages: %s", paste(parts, collapse = "; "))
}
