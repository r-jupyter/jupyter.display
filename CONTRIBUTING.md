# Developing jupyter.display

Follow the [tidyverse style guide](https://style.tidyverse.org/) for R
code and the workflows in [R Packages](https://r-pkgs.org/) for package
development.

- Format R code with [Air](https://posit-dev.github.io/air/), configured
  in `air.toml`. CI checks the formatting.
- Use roxygen2 with Markdown for documentation. Regenerate and commit
  `man/` and `NAMESPACE` when their source changes.
- Write focused testthat tests for each function as it is added. Tests
  run outside a kernel: mock the kernel where a test needs one.
- Keep runtime dependencies lean, and loading free of side effects:
  jupyter.display must not change options, devices or functions when it
  is loaded.
- Run `R CMD check` on a built source tarball before release.


## Relationship with hera

hera has the generics, `mime_bundle()` and `mime_types()`, and shows
values; jupyter.display gives R's everyday classes their representations,
as methods of these generics. A package that represents its own classes
depends on hera only.
