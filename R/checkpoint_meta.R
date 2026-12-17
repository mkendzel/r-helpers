# What a checkpoint's record says about the object and the session that made
# it. Each gatherer is wrapped so a failure to collect metadata cannot block
# or break saving the object.

#' Packages named in checkpoint records
#'
#' Loaded packages in this list are named in a checkpoint's `.md` header and
#' "Recreate" section, and changes to their versions are listed under
#' "Changes". Every loaded package is listed at the bottom of the `.md`.
#'
#' @export
checkpoint_key_pkgs <- c(
  # single-cell
  "Seurat", "SeuratObject", "hdf5r", "harmony", "SoupX", "DoubletFinder", "UCell",
  "CellChat", "nichenetr", "presto",
  # bulk RNA / DE
  "DESeq2", "edgeR", "apeglm", "limma",
  # enrichment and annotation
  "fgsea", "clusterProfiler", "AnnotationDbi", "org.Hs.eg.db", "org.Mm.eg.db",
  # general
  "Matrix", "qs2", "ggplot2", "patchwork", "dplyr", "purrr", "tidyr"
)

# Parses a line spec into integer line indices. Accepts dash ranges
# ("1-14,18-20"), R-style colon ranges with an optional c() wrapper
# ("c(1:10,12:40)"), or a numeric vector. Returns integer(0) for empty/NULL.
parse_line_ranges <- function(spec) {
  if (is.null(spec) || length(spec) == 0) return(integer(0))
  if (is.numeric(spec)) return(as.integer(spec))

  spec <- gsub("\\s+", "", as.character(spec))
  spec <- sub("^c\\((.*)\\)$", "\\1", spec)
  if (!nzchar(spec)) return(integer(0))

  parts <- strsplit(spec, ",", fixed = TRUE)[[1]]
  idx <- lapply(parts, function(p) {
    if (grepl("[-:]", p)) {
      ends <- as.integer(strsplit(p, "[-:]")[[1]])
      if (length(ends) != 2L || anyNA(ends)) stop("Bad line range: ", p)
      if (ends[2] < ends[1]) stop("Descending line range: ", p)
      seq.int(ends[1], ends[2])
    } else {
      n <- as.integer(p)
      if (is.na(n)) stop("Bad line number: ", p)
      n
    }
  })
  unique(unlist(idx))
}

# Collapses sorted integer indices into a compact "1-10, 12-40" string.
.format_line_spec <- function(idx) {
  idx <- sort(unique(as.integer(idx)))
  if (length(idx) == 0) return("")
  breaks <- c(0, which(diff(idx) != 1), length(idx))
  runs <- vapply(seq_len(length(breaks) - 1), function(i) {
    run <- idx[(breaks[i] + 1):breaks[i + 1]]
    if (length(run) == 1) as.character(run) else sprintf("%d-%d", run[1], run[length(run)])
  }, character(1))
  paste(runs, collapse = ", ")
}

#' Read script lines to record
#'
#' @param spec Lines to read: dash ranges (`"1-14,18-20"`), R-style ranges
#'   (`"c(1:10,12:40)"`) or a numeric vector.
#' @param script Path to read from; all lines when `spec` is `NULL`. Without it,
#'   reads the script focused in the editor (RStudio, or Positron through its
#'   rstudioapi shim).
#' @return `list(script, spec, code)`, or `NULL` when no lines can be read.
#' @export
capture_script_lines <- function(spec, script = NULL) {
  tryCatch({
    if (!is.null(script)) {
      contents <- readLines(script, warn = FALSE)
      name     <- basename(script)
      if (is.null(spec)) spec <- seq_along(contents)
    } else {
      if (is.null(spec)) return(NULL)
      if (!requireNamespace("rstudioapi", quietly = TRUE) ||
          !rstudioapi::isAvailable()) return(NULL)

      ctx <- rstudioapi::getSourceEditorContext()
      if (is.null(ctx)) return(NULL)

      contents <- ctx$contents
      name     <- if (nzchar(ctx$path)) basename(ctx$path) else "(unsaved editor)"
    }

    idx <- parse_line_ranges(spec)
    idx <- sort(unique(idx[idx >= 1 & idx <= length(contents)]))
    if (length(idx) == 0) return(NULL)

    list(script = name, spec = .format_line_spec(idx), code = contents[idx])
  }, error = function(e) NULL)
}

#' Collect provenance for a saved result
#'
#' Never errors; a fact that cannot be collected is `NA`.
#'
#' @return A list: `timestamp`, `user`, `host`, `r_version`, `platform`,
#'   `script` (the script being run, found as in [save_checkpoint()]),
#'   `packages` (named versions of loaded packages) and `git` (short commit and
#'   number of modified files).
#' @export
capture_provenance <- function() {
  prov <- basic_provenance()
  prov$script <- tryCatch(detect_run()$path %||% NA, error = function(e) NA)
  prov$packages <- loaded_packages()
  prov$git <- tryCatch({
    git <- git_state()
    if (is.null(git) || is.na(git$commit)) {
      NA
    } else {
      sprintf("%s (%s)", git$commit,
              if (git$n_changed > 0) sprintf("dirty: %d files modified", git$n_changed) else "clean")
    }
  }, error = function(e) NA)
  prov
}

# When, where and by whom
basic_provenance <- function() {
  list(
    timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
    user      = tryCatch(unname(Sys.info()[["user"]]),     error = function(e) NA),
    host      = tryCatch(unname(Sys.info()[["nodename"]]), error = function(e) NA),
    r_version = R.version.string,
    platform  = R.version$platform
  )
}

# Named versions of loaded packages, sorted by name
loaded_packages <- function() {
  tryCatch({
    loaded <- loadedNamespaces()
    vers <- vapply(loaded, function(p) {
      tryCatch(as.character(utils::packageVersion(p)), error = function(e) NA_character_)
    }, character(1))
    vers <- vers[!is.na(vers)]
    vers[order(names(vers))]
  }, error = function(e) character(0))
}

# ---- Object summary for the record's header ----------------------------------
# Counts and names that can be compared between versions without loading them.

# Names worth listing; long vectors are left out and only counted
cap_names <- function(x, n = 100) {
  if (is.null(x) || length(x) == 0 || length(x) > n) return(NULL)
  as.character(x)
}

object_summary <- function(obj) {
  s <- tryCatch({
    if (methods::is(obj, "Seurat")) {
      summary_seurat(obj)
    } else if (methods::is(obj, "DESeqDataSet")) {
      summary_deseq(obj)
    } else if (is.data.frame(obj)) {
      list(rows = nrow(obj), columns = ncol(obj), column_names = cap_names(names(obj)))
    } else if (length(dim(obj)) == 2) {
      list(rows = nrow(obj), columns = ncol(obj))
    } else if (is.list(obj)) {
      summary_list(obj)
    } else {
      list(length = length(obj))
    }
  }, error = function(e) list())
  drop_null(c(list(class = class(obj)[1]), s))
}

summary_seurat <- function(obj) {
  md <- tryCatch(obj@meta.data, error = function(e) NULL)
  groups <- list()
  for (cn in intersect(.checkpoint_key_meta, names(md))) {
    tb <- table(md[[cn]], useNA = "ifany")
    if (length(tb) == 0 || length(tb) > 30) next
    lbl <- names(tb)
    lbl[is.na(lbl)] <- "NA"
    groups[[cn]] <- as.list(with_names(as.integer(tb), lbl))
  }
  list(
    features = nrow(obj),
    cells = ncol(obj),
    assays = tryCatch(names(obj@assays), error = function(e) NULL),
    default_assay = tryCatch(obj@active.assay, error = function(e) NULL),
    reductions = tryCatch(cap_names(names(obj@reductions)), error = function(e) NULL),
    metadata_columns = cap_names(names(md)),
    cells_per_group = if (length(groups) > 0) groups,
    identities = tryCatch(length(levels(obj@active.ident)), error = function(e) NULL)
  )
}

summary_deseq <- function(obj) {
  cond <- tryCatch(SummarizedExperiment::colData(obj)$condition, error = function(e) NULL)
  list(
    genes = nrow(obj),
    samples = ncol(obj),
    design = tryCatch(paste(deparse(DESeq2::design(obj)), collapse = " "), error = function(e) NULL),
    conditions = if (is.factor(cond)) levels(cond)
  )
}

summary_list <- function(obj) {
  nm <- names(obj)
  sizes <- NULL
  if (!is.null(nm) && length(obj) <= 100 && !anyDuplicated(nm) && all(nzchar(nm))) {
    sizes <- vapply(obj, function(x) {
      if (methods::is(x, "Seurat")) ncol(x)
      else if (!is.null(nrow(x))) nrow(x)
      else length(x)
    }, numeric(1))
    sizes <- as.list(with_names(as.integer(sizes), nm))
  }
  list(elements = length(obj), element_names = cap_names(nm), element_sizes = sizes)
}

with_names <- function(x, nm) {
  names(x) <- nm
  x
}

# Settings of each step recorded in a Seurat object (obj@commands), keeping
# single values such as resolution or dims; NULL for other objects.
seurat_steps <- function(obj) {
  if (!methods::is(obj, "Seurat")) return(NULL)
  cmds <- tryCatch(obj@commands, error = function(e) NULL)
  if (length(cmds) == 0) return(NULL)
  tryCatch(lapply(cmds, function(cmd) {
    p <- tryCatch(methods::slot(cmd, "params"), error = function(e) list())
    p <- p[vapply(p, function(v) is.atomic(v) && length(v) == 1L, logical(1))]
    lapply(p, function(v) {
      if (is.factor(v)) as.character(v) else if (is.double(v)) signif(v, 6) else v
    })
  }), error = function(e) NULL)
}

# Dispatches on object type and returns a character vector of bullet bodies.
describe_object <- function(obj) {
  tryCatch({
    if (methods::is(obj, "Seurat")) {
      describe_seurat(obj)
    } else if (methods::is(obj, "DESeqDataSet")) {
      describe_deseq(obj)
    } else if (is.matrix(obj)) {
      describe_matrix(obj)
    } else if (is.data.frame(obj)) {
      describe_data_frame(obj)
    } else if (is.list(obj)) {
      describe_list(obj)
    } else {
      describe_default(obj)
    }
  }, error = function(e) describe_default(obj))
}

# Builds the one-line type and size summary used in the header.
object_headline <- function(obj) {
  tryCatch({
    cls <- class(obj)[1]
    size <- format(utils::object.size(obj), units = "auto")
    dim_str <- if (methods::is(obj, "Seurat")) {
      sprintf("%d features x %d cells", nrow(obj), ncol(obj))
    } else if (!is.null(dim(obj))) {
      paste(dim(obj), collapse = " x ")
    } else {
      paste0("length ", length(obj))
    }
    sprintf("%s, %s, %s", cls, dim_str, size)
  }, error = function(e) class(obj)[1])
}

# Joins names, truncating to n with a count suffix when longer.
.trunc_names <- function(x, n = 12) {
  if (length(x) <= n) return(paste(x, collapse = ", "))
  paste0(paste(utils::head(x, n), collapse = ", "), ", ... (", length(x), " total)")
}

# Metadata columns whose level breakdown is worth recording in full.
.checkpoint_key_meta <- c(
  "sample_id", "treatment", "condition", "infection_status",
  "infection_status_original", "seurat_clusters", "soup_group"
)

describe_seurat <- function(obj) {
  out <- sprintf("Seurat object: %d features x %d cells", nrow(obj), ncol(obj))

  assays <- tryCatch(names(obj@assays), error = function(e) NULL)
  if (length(assays) > 0) {
    da <- tryCatch(SeuratObject::DefaultAssay(obj), error = function(e) NA_character_)
    out <- c(out, sprintf("Assays (%d): %s%s", length(assays),
                          paste(assays, collapse = ", "),
                          if (!is.na(da)) sprintf("  [default: %s]", da) else ""))
  }

  layers <- tryCatch(SeuratObject::Layers(obj), error = function(e) NULL)
  if (length(layers) > 0) out <- c(out, sprintf("Layers: %s", .trunc_names(layers)))

  reds <- tryCatch(names(obj@reductions), error = function(e) NULL)
  if (length(reds) > 0) out <- c(out, sprintf("Reductions: %s", paste(reds, collapse = ", ")))

  md <- tryCatch(obj@meta.data, error = function(e) NULL)
  if (!is.null(md)) {
    out <- c(out, sprintf("Metadata columns (%d): %s", ncol(md),
                          .trunc_names(names(md), 15)))
    for (cn in intersect(.checkpoint_key_meta, names(md))) {
      tb <- tryCatch(table(md[[cn]], useNA = "ifany"), error = function(e) NULL)
      if (is.null(tb) || length(tb) == 0 || length(tb) > 30) next
      lbl <- names(tb); lbl[is.na(lbl)] <- "NA"
      # " | " separates levels because sample names may contain commas
      out <- c(out, sprintf("  %s: %s", cn,
                            paste(sprintf("%s (n=%d)", lbl, as.integer(tb)),
                                  collapse = " | ")))
    }
  }

  idents <- tryCatch(levels(SeuratObject::Idents(obj)), error = function(e) NULL)
  if (length(idents) > 0) {
    out <- c(out, sprintf("Active idents (%d): %s", length(idents), .trunc_names(idents)))
  }

  out
}

describe_matrix <- function(obj) {
  c(
    sprintf("Dimensions: %d rows x %d cols", nrow(obj), ncol(obj)),
    if (!is.null(colnames(obj)))
      sprintf("Columns/samples (%d): %s", ncol(obj), .trunc_names(colnames(obj)))
  )
}

describe_data_frame <- function(obj) {
  c(
    sprintf("Dimensions: %d rows x %d cols", nrow(obj), ncol(obj)),
    sprintf("Columns (%d): %s", ncol(obj), .trunc_names(names(obj)))
  )
}

describe_list <- function(obj) {
  nm <- names(obj)
  all_seurat <- length(obj) > 0 &&
    all(vapply(obj, function(x) methods::is(x, "Seurat"), logical(1)))

  rows <- vapply(obj, function(x) {
    if (methods::is(x, "Seurat")) as.character(ncol(x))
    else if (!is.null(nrow(x))) as.character(nrow(x))
    else as.character(length(x))
  }, character(1))

  c(
    sprintf("List of %d element(s)%s", length(obj),
            if (all_seurat) " -- all Seurat objects, n = cells" else ""),
    if (!is.null(nm))
      sprintf("Elements: %s", .trunc_names(paste0(nm, " (n=", rows, ")")))
  )
}

describe_deseq <- function(obj) {
  design_str <- tryCatch(paste(deparse(DESeq2::design(obj)), collapse = " "),
                         error = function(e) NA)
  cond <- tryCatch(SummarizedExperiment::colData(obj)$condition,
                  error = function(e) NULL)
  out <- c(
    sprintf("DESeqDataSet: %d genes x %d samples", nrow(obj), ncol(obj)),
    if (!is.na(design_str)) sprintf("Design: %s", design_str)
  )
  if (is.factor(cond)) {
    out <- c(out,
      sprintf("Reference condition: %s", levels(cond)[1]),
      sprintf("Conditions: %s", paste(levels(cond), collapse = ", "))
    )
  }
  sf <- tryCatch(!is.null(DESeq2::sizeFactors(obj)), error = function(e) FALSE)
  disp_set <- tryCatch(!all(is.na(DESeq2::dispersions(obj))), error = function(e) FALSE)
  out <- c(out,
    sprintf("Size factors estimated: %s", sf),
    sprintf("Dispersions estimated: %s", disp_set)
  )
  out
}

describe_default <- function(obj) {
  c(
    sprintf("Class: %s", paste(class(obj), collapse = ", ")),
    sprintf("Length: %d", length(obj))
  )
}

