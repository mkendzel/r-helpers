# rhelpers

Helper functions shared by the lab's analysis projects, packaged so every project
installs one copy instead of keeping its own.

Currently: versioned checkpoints (`save_checkpoint()`, `load_checkpoint()`,
`list_checkpoints()`), each saved with a `.md` recording what the object
contains, the code that made it, and the package versions and git commit in use.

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
