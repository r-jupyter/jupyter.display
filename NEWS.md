# jupyter.display (development version)

* `display_methods()` lists the classes jupyter.display represents, as
  which MIME types, how, and the option that turns each on or off. Its
  documentation is the contract for adding a representation.

* Each representation can be turned off with its option, such as
  `options(jupyter.display.tags = FALSE)`, which leaves the others on, and
  all of them with `options(jupyter.display = FALSE)`. The kernel no longer
  has its own, `jupyter.rich_display` (jupyter-xeus/xeus-r#370).

* Data frames, tibbles and matrices are HTML tables, with their dimensions
  and column types, and the first and last rows and columns of large ones
  (`jupyter.display.max_rows`, `jupyter.display.max_cols`). Tables are on
  when jupyter.display is attached, or with the `jupyter.display.tables`
  option (r-jupyter/hera#20).

* htmltools tags are standalone HTML pages, with their HTML dependencies
  inlined, shown isolated in the notebook. These methods move from hera
  (r-jupyter/hera#37).
