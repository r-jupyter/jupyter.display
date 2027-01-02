# jupyter.display <img src="man/figures/logo.png" align="right" height="139" alt="" />

<!-- badges: start -->
[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/r-jupyter/jupyter.display/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/r-jupyter/jupyter.display/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Rich representations of everyday R values in Jupyter notebooks, through
the [xeus-r](https://github.com/jupyter-xeus/xeus-r) kernel: data frames,
tibbles and matrices as tables, and
[htmltools](https://rstudio.github.io/htmltools/) tags and
[gt](https://gt.rstudio.com) tables as HTML. Without it,
values show as `print()` writes them.

It needs xeus-r 1.0.0 and hera 1.0.0, or later.

```r
library(jupyter.display)

head(mtcars)
htmltools::tags$p("Hello ", htmltools::tags$b("world"))
```

[Tables and HTML in notebooks](https://paon.science/jupyter.display/articles/tables.html)
shows what they look like in JupyterLab.

The representations are methods of the generics of
[hera](https://github.com/r-jupyter/hera), `mime_bundle()` and
`mime_types()`. They are standard MIME types, `text/html` and `text/plain`,
which JupyterLab renders without an extension. `text/plain` stays what
`print()` writes, so Jupyter console and logs are unchanged.

Tables change how every data frame shows: they are on when jupyter.display
is attached, by `library(jupyter.display)` or `library(jupyter)`, and not
when another package only loads it.

`display_methods()` lists the classes it represents, and how. Turn them off
or on by class, or by group:

```r
display_disable("matrix")
display_disable(group = "tags")
display_enable(group = "tables")
```

`options(jupyter.display = FALSE)` turns them all off. `display_options()`
sets their options, such as the size of tables:

```r
display_options(group = "tables", max_rows = 100)
```

Other packages can offer representations of the same classes, such as data
frames as interactive tables, with `display_provide()`. Loading them changes
nothing: `display_methods()` lists what they offer, and `display_use()`
chooses, here for a package that provides `"reactable"`:

```r
display_use("data.frame", "reactable")
```

The JupyterLab extension
[jupyterlab-r-display](https://github.com/r-jupyter/jupyterlab-r-display)
shows these choices in a panel, and makes them with a click: see [Choosing
how values show, in
JupyterLab](https://paon.science/jupyter.display/articles/panel.html). It
is optional: without it, values show the same. It is a first attempt, and
it might change.

## Installation

jupyter.display is on conda-forge, as `r-jupyter.display`. With
[Pixi](https://pixi.sh), in a project that uses conda-forge:

```bash
pixi add xeus-r jupyterlab r-jupyter.display
```

or with conda:

```bash
conda install -c conda-forge xeus-r jupyterlab r-jupyter.display
```

For the panel, add `jupyterlab-r-display`, from conda-forge too.

For the development version, from R:

```r
pak::pak("r-jupyter/jupyter.display")
```

See [r-jupyter/roadmap#23](https://github.com/r-jupyter/roadmap/issues/23)
for its design, and what it will represent next.
