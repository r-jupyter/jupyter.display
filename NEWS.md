# jupyter.display (development version)

* Data frames, tibbles and matrices are HTML tables, with their dimensions
  and column types, and the first and last rows and columns of large ones
  (`jupyter.display.max_rows`, `jupyter.display.max_cols`). Tables are on
  when jupyter.display is attached, or with the `jupyter.display.tables`
  option (r-jupyter/hera#20).

* htmltools tags are standalone HTML pages, with their HTML dependencies
  inlined, shown isolated in the notebook. These methods move from hera
  (r-jupyter/hera#37).
