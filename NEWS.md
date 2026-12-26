# jupyter.display (development version)

# jupyter.display 0.1.0

First release: rich representations of everyday R values in Jupyter
notebooks, for xeus-r 1.0.0 and hera 1.0.0. It needs R 4.6.0 or later.

* `display_enable()`, `display_disable()`, `display_reset()` and
  `display_options()` splice lists with `!!!`, such as
  `display_options(group = "tables", !!!limits)`.

* Packages offer other representations of a class, such as data frames as
  interactive tables, with `display_provide()`, and users choose one with
  `display_use()`. Loading such a package changes nothing until then. A
  class can also join a group by a conversion, such as an Arrow table as a
  table (#4).

* `display_methods()` lists the representations of each class
  jupyter.display represents, its own and those other packages provide: the
  one in use, what it offers, its MIME types, its group, and whether the
  class is on.

* `display_disable()` turns representations off by class, such as
  `display_disable("matrix")`, or by group, `display_disable(group =
  "tags")`, and leaves the others on; `display_enable()` turns them on, and
  `display_reset()` back to their default. `options(jupyter.display = FALSE)`
  turns them all off: the kernel no longer has its own,
  `jupyter.rich_display` (jupyter-xeus/xeus-r#370).

* `display_options()` sets options of representations, by class or by
  group, such as `display_options(group = "tables", max_rows = 100)`.

* A subclass follows the settings and options of its class, unless it has
  its own: `display_disable("tbl_df")` shows tibbles as text, and leaves
  other data frames tables.

* Frontends with the optional JupyterLab extension jupyterlab-r-display
  show the classes represented and their settings, and change them, over
  the display protocol (r-jupyter/roadmap#24). jupyter.display declares the
  feature with its extension optional, so `jupyter::jupyter_sitrep()`
  reports it as working without it.

* Data frames, tibbles and matrices are HTML tables, with their dimensions
  and column types, and the first and last rows and columns of large ones
  (`max_rows` and `max_cols` of `display_options()`). Tables are on when
  jupyter.display is attached (r-jupyter/hera#20).

* Tables of tibbles follow their `print()`: pillar formats their caption,
  with the groups of grouped data, the types of their columns and their
  cells, with as many significant digits as `pillar.sigfig` says.

* htmltools tags are standalone HTML pages, with their HTML dependencies
  inlined, shown isolated in the notebook. These methods move from hera
  (r-jupyter/hera#37).

* `anova()` tables and multivariate time series stay text, as their
  `print()` says more than a table: `display_enable("anova")` and
  `display_enable("mts")` make them tables.

* gt tables, and groups of them, are represented as HTML, shown isolated.
  Without jupyter.display they open in a browser, and the cell shows nothing.
  `display_disable(group = "gt")` turns them off.

* htmltools tags marked with `htmltools::browsable()` have a text
  representation, and no longer open in a browser as well.
