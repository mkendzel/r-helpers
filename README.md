# rhelpers

Helper functions shared by the lab's analysis projects, packaged so every project
installs one copy instead of keeping its own.

Currently: versioned checkpoints for long pipeline runs. Each checkpoint is
saved with a `.md` record of what it is, what changed since its previous
version, and how to recreate it.

## Checkpoints

```r
seu <- load_checkpoint("seurat_raw")
# ... QC ...
save_checkpoint(seu, "seurat_qc",
  notes = "Merged Seurat after QC: nFeature > 200, percent.mt < 10")
```

`notes` is required: say what the checkpoint is and the choices that made it,
and on later versions why it changed. Everything else in the record is
collected automatically:

- an exact copy of the script that made it, in `data/checkpoints/_scripts/`
  (stored once per distinct version of the script), plus copies of any
  uncommitted `.R` files in the repository
- the checkpoints loaded with `load_checkpoint()` during the run, with their
  versions
- a summary of the object, and for Seurat objects the settings of each step
  recorded in it (resolution, dims, ...)
- the git commit, R version and package versions
- from v02 on, what changed since the previous version, including the script
  diff

If `notes` is missing, the object is still saved. Run line by line, you are
asked for the notes in the console. Run as a whole script (Positron's Run
button, `source()`, Rscript, knitr), the run carries on; when it finishes, an
error lists every checkpoint saved without notes with the call that adds them:

```r
annotate_checkpoint("seurat_qc", 2, notes = "...")
```

| Function | What it does |
|---|---|
| `list_checkpoints()` | Versions, sizes, dates and the start of each one's notes |
| `checkpoint_recipe("seurat_qc", 2)` | How v02 was made, and the commands to rerun it with the same input versions |
| `options(rhelpers.pin = list(seurat_raw = 1))` | Makes `load_checkpoint("seurat_raw")` load v01 instead of the latest |

Records written by rhelpers 0.1.0 still load and list. The next version saved
after one says its changes can't be listed.

## Use it in a project

Run once in the project (it uses renv):

```r
renv::install("mkendzel/r-helpers")
renv::snapshot()
```

Commit the updated `renv.lock`. Then load it at the top of scripts:

```r
library(rhelpers)
```

Keep project-specific helpers in the project's own `R/` folder as before. Don't
keep copies of `checkpoint.R` or `checkpoint_meta.R` there: a sourced copy
replaces the package's version of the same function.

## Change a helper

1. Edit the file in this repo's `R/` folder.
2. If you added or renamed a function, or changed its `#'` comments, run
   `roxygen2::roxygenise()` to update `NAMESPACE` and `man/`.
3. Commit and push.

To try a change in a project before pushing, run
`devtools::load_all("C:/Suthar Lab/repos/r-helpers")` in that project's session.

## Update a project to the latest helpers

Projects keep the version they installed until you update them, so a change here
never alters an analysis you've already run. To move a project to the latest
version:

```r
renv::install("mkendzel/r-helpers")
renv::snapshot()
```

Then commit `renv.lock`, which records the exact r-helpers commit the project uses.

Moving from 0.1.0 to 0.2.0: every `save_checkpoint()` call needs `notes =`.
`script =` is no longer needed, since the script is found automatically.
