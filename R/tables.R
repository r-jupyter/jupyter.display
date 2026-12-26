#' Data frames and matrices as tables
#'
#' @description
#' Data frames, tibbles and matrices are represented as:
#'
#' * `text/plain`: what `print()` writes, as without jupyter.display, so that
#'   Jupyter console and logs are unchanged.
#' * `text/html`: a table, with the dimensions in its caption and the type of
#'   each column of a data frame under its name. Large tables show their
#'   first and last rows and columns.
#'
#' The table follows what `print()` writes. Data frames and matrices are
#' formatted with base R's `format()`. Tibbles, and other classes built on
#' them, are formatted with [pillar](https://pillar.r-lib.org), as they print:
#' their caption is [pillar::tbl_sum()], with the groups of grouped data for
#' example, the types of their columns [pillar::type_sum()], and their cells
#' [pillar::pillar_shaft()], with as many significant digits as
#' `pillar.sigfig` says.
#'
#' These are methods of [hera::mime_bundle()] and [hera::mime_types()],
#' registered when jupyter.display is loaded.
#'
#' @section Text only:
#' Some objects are data frames or matrices whose `print()` says more than a
#' table would: `anova()` tables, with their heading and significance codes,
#' and multivariate time series, with their dates. They stay text, unless
#' turned on with `display_enable("anova")` or `display_enable("mts")`.
#'
#' @section Opt in:
#' Tables change how every data frame shows, which is what attaching
#' jupyter.display, or jupyter, is for. A package that loads jupyter.display
#' without attaching it doesn't change them. [display_enable()] and
#' [display_disable()] decide instead, for data frames or matrices, or both
#' with `group = "tables"`.
#'
#' Other packages may offer other tables: [display_use()] chooses one.
#'
#' `display_options(group = "tables", max_rows = , max_cols = )` sets the
#' most rows and columns a table shows, 60 and 20 by default: see
#' [display_options()].
#'
#' @inheritParams hera::mime_bundle
#'
#' @returns
#' * `mime_types()`: `c("text/plain", "text/html")` when tables are on,
#'   `"text/plain"` otherwise.
#' * `mime_bundle()`: a list with `data`, the representations named by MIME
#'   type, and `metadata`.
#'
#' @examples
#' old <- display_enable("data.frame")
#' bundle <- hera::mime_bundle(head(mtcars, 3))
#' cat(bundle$data[["text/html"]])
#' display_restore(old)
#'
#' @name tables
NULL

#' @rdname tables
#' @exportS3Method hera::mime_types
mime_types.data.frame <- function(x) {
  provider <- provider_in_use("data.frame", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  c("text/plain", provider$mime_types)
}

#' @rdname tables
#' @exportS3Method hera::mime_types
mime_types.matrix <- function(x) {
  provider <- provider_in_use("matrix", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  c("text/plain", provider$mime_types)
}

#' @rdname tables
#' @exportS3Method hera::mime_bundle
mime_bundle.data.frame <- function(x, mimetypes = mime_types(x), ...) {
  provider <- provider_in_use("data.frame", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  bundle <- NextMethod(mimetypes = intersect(mimetypes, "text/plain"))
  provided_bundle(bundle, provider, "data.frame", x, mimetypes)
}

#' @rdname tables
#' @exportS3Method hera::mime_bundle
mime_bundle.matrix <- function(x, mimetypes = mime_types(x), ...) {
  provider <- provider_in_use("matrix", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  bundle <- NextMethod(mimetypes = intersect(mimetypes, "text/plain"))
  provided_bundle(bundle, provider, "matrix", x, mimetypes)
}

# The representation "table", of a data frame or a matrix. `options` are those
# of the class it is for, which may be one converted to a data frame.
table_bundle <- function(x, options) {
  html <- if (is.data.frame(x)) {
    data_frame_html(x, options)
  } else if (is.matrix(x)) {
    matrix_html(x, options)
  } else {
    stop(
      "A table is made from a data frame or a matrix, not from ",
      class(x)[[1L]],
      ".",
      call. = FALSE
    )
  }
  list(data = list("text/html" = html))
}

data_frame_html <- function(x, options) {
  rows <- truncated(nrow(x), options$max_rows)
  cols <- truncated(ncol(x), options$max_cols)

  cells <- matrix(
    character(),
    nrow = length(rows$index),
    ncol = length(cols$index)
  )
  # Tibbles print with pillar, data frames with format(): their tables too.
  pillar <- inherits(x, "tbl") && requireNamespace("pillar", quietly = TRUE)
  format_cells <- if (pillar) format_pillar else format_column
  type <- if (pillar) pillar::type_sum else type_abbr

  for (j in seq_along(cols$index)) {
    cells[, j] <- format_cells(slice_rows(x[[cols$index[j]]], rows$index))
  }

  # tibbles have no row names, and print() of a data frame shows them.
  row_names <- if (!inherits(x, "tbl")) {
    with_gap(rownames(x)[rows$index], rows$gap, vertical_ellipsis)
  }

  html_table(
    cells = with_gaps(cells, rows$gap, cols$gap),
    caption = if (pillar) {
      pillar_caption(x)
    } else {
      paste0("A data frame: ", dimensions(x))
    },
    header = with_gap(names(x)[cols$index], cols$gap, horizontal_ellipsis),
    types = with_gap(
      sprintf("<%s>", vapply(unclass(x)[cols$index], type, "")),
      cols$gap,
      ""
    ),
    row_names = row_names
  )
}

# The caption of a tibble, as its header in print(): "A tibble: 3 x 4", and
# for grouped data "Groups: g [2]", one line each.
pillar_caption <- function(x) {
  local_pillar_html()
  summary <- pillar::tbl_sum(x)
  paste0(names(summary), ": ", summary)
}

# The text of each element of a column, as pillar formats it when a tibble
# prints, without its terminal styles and the spaces that align it.
format_pillar <- function(x) {
  if (is.data.frame(x) || is.matrix(x)) {
    return(format_column(x))
  }
  if (is.character(x) && !is.object(x)) {
    x <- valid_utf8(x)
  }
  local_pillar_html()
  shaft <- pillar::pillar_shaft(x)
  text <- as.character(format(shaft, width = pillar::get_max_extent(shaft)))
  trimws(gsub("\033\\[[0-9;]*m", "", text))
}

# pillar's output for HTML, whatever the console: no colours, and Unicode
# symbols, such as the times of dimensions, since HTML is UTF-8.
local_pillar_html <- function(envir = parent.frame()) {
  old <- options(cli.num_colors = 1L, cli.unicode = TRUE)
  do.call(on.exit, list(substitute(options(old)), add = TRUE), envir = envir)
}

matrix_html <- function(x, options) {
  rows <- truncated(nrow(x), options$max_rows)
  cols <- truncated(ncol(x), options$max_cols)

  values <- x[rows$index, cols$index, drop = FALSE]
  cells <- matrix(character(), nrow = nrow(values), ncol = ncol(values))
  cells[] <- if (is.list(values)) {
    vapply(values, format_list_element, character(1))
  } else if (is.character(values)) {
    ifelse(is.na(values), "NA", values)
  } else {
    trimws(format(values))
  }

  html_table(
    cells = with_gaps(cells, rows$gap, cols$gap),
    caption = paste0(
      "A matrix: ",
      dimensions(x),
      " of type ",
      type_abbr(as.vector(x[0, 0]))
    ),
    header = if (!is.null(colnames(x))) {
      with_gap(colnames(x)[cols$index], cols$gap, horizontal_ellipsis)
    },
    row_names = if (!is.null(rownames(x))) {
      with_gap(rownames(x)[rows$index], rows$gap, vertical_ellipsis)
    }
  )
}

# An HTML table of `cells`, a character matrix of text, escaped here. The
# caption may have several lines.
# `header` and `types` have an element for each column, `row_names` for each
# row; NULL leaves them out.
html_table <- function(
  cells,
  caption,
  header = NULL,
  types = NULL,
  row_names = NULL
) {
  escape <- function(x) htmltools::htmlEscape(valid_utf8(as.character(x)))
  corner <- if (!is.null(row_names)) "<th></th>"

  head_row <- function(x) {
    paste0(
      "<tr>",
      corner,
      paste0(
        '<th scope="col">',
        escape(x),
        "</th>",
        collapse = "",
        recycle0 = TRUE
      ),
      "</tr>"
    )
  }

  thead <- if (ncol(cells) > 0L && (!is.null(header) || !is.null(types))) {
    paste0(
      "<thead>\n",
      if (!is.null(header)) paste0(head_row(header), "\n"),
      if (!is.null(types)) paste0(head_row(types), "\n"),
      "</thead>\n"
    )
  }

  body_rows <- vapply(
    seq_len(nrow(cells)),
    function(i) {
      paste0(
        "<tr>",
        if (!is.null(row_names)) {
          paste0('<th scope="row">', escape(row_names[[i]]), "</th>")
        },
        paste0(
          "<td>",
          escape(cells[i, ]),
          "</td>",
          collapse = "",
          recycle0 = TRUE
        ),
        "</tr>"
      )
    },
    character(1)
  )

  paste0(
    '<table class="dataframe">\n',
    "<caption>",
    paste(escape(caption), collapse = "<br>"),
    "</caption>\n",
    thead,
    "<tbody>\n",
    paste0(body_rows, "\n", collapse = ""),
    "</tbody>\n",
    "</table>"
  )
}


# The indices of `n` elements to show, at most `max`: the first and the last
# ones, and the position of the gap between them, or NA.
truncated <- function(n, max) {
  if (n <= max) {
    return(list(index = seq_len(n), gap = NA_integer_))
  }
  head <- ceiling(max / 2)
  tail <- max - head
  list(
    index = c(seq_len(head), seq.int(to = n, length.out = tail)),
    gap = as.integer(head)
  )
}

vertical_ellipsis <- "\u22ee"
horizontal_ellipsis <- "\u22ef"

with_gap <- function(x, gap, value) {
  if (is.na(gap)) {
    return(x)
  }
  c(x[seq_len(gap)], value, x[-seq_len(gap)])
}

with_gaps <- function(cells, row_gap, col_gap) {
  if (!is.na(col_gap)) {
    left <- seq_len(col_gap)
    cells <- cbind(
      cells[, left, drop = FALSE],
      horizontal_ellipsis,
      cells[, -left, drop = FALSE]
    )
  }
  if (!is.na(row_gap)) {
    top <- seq_len(row_gap)
    cells <- rbind(
      cells[top, , drop = FALSE],
      vertical_ellipsis,
      cells[-top, , drop = FALSE]
    )
  }
  cells
}

dimensions <- function(x) {
  paste(nrow(x), ncol(x), sep = " \u00d7 ")
}

slice_rows <- function(x, index) {
  if (is.data.frame(x) || is.matrix(x)) {
    x[index, , drop = FALSE]
  } else {
    x[index]
  }
}

# The text of each element of a column.
format_column <- function(x) {
  if (is.data.frame(x)) {
    if (!ncol(x)) {
      return(rep("", nrow(x)))
    }
    # By column, as format() of a tibble is the text of its print().
    columns <- unname(lapply(as.list(x), format_column))
    return(do.call(paste, c(columns, sep = ", ")))
  }
  if (is.matrix(x)) {
    values <- format(x)
    return(unname(apply(values, 1, paste, collapse = ", ")))
  }
  if (is.list(x)) {
    # Vectors made of lists, such as date-times in POSIXlt and sf's
    # geometries, have a format() method with a text for each element.
    text <- if (is.object(x)) tryCatch(format(x), error = function(cnd) NULL)
    if (is.character(text) && length(text) == length(x)) {
      return(trimws(valid_utf8(text)))
    }
    return(vapply(x, format_list_element, character(1), USE.NAMES = FALSE))
  }
  if (is.character(x) && !is.object(x)) {
    return(ifelse(is.na(x), "NA", x))
  }
  trimws(valid_utf8(format(x)))
}

# Text that isn't valid in its encoding would be invalid JSON, and the kernel
# couldn't send it: its bytes show instead, as <e9>.
valid_utf8 <- function(x) {
  x <- enc2utf8(x)
  bad <- !validUTF8(x)
  x[bad] <- iconv(x[bad], "UTF-8", "UTF-8", sub = "byte")
  x
}

format_list_element <- function(x) {
  if (is.null(x)) {
    return("NULL")
  }
  if (is.atomic(x) && length(x) == 1L && !is.object(x)) {
    return(format_column(x))
  }
  if (is.data.frame(x)) {
    return(paste0("<df [", dimensions(x), "]>"))
  }
  paste0("<", type_abbr(x), " [", length(x), "]>")
}

# The abbreviated type of a column, as tibbles show it.
type_abbr <- function(x) {
  if (is.ordered(x)) {
    return("ord")
  }
  if (is.factor(x)) {
    return("fct")
  }
  if (inherits(x, "Date")) {
    return("date")
  }
  if (inherits(x, "POSIXt")) {
    return("dttm")
  }
  if (inherits(x, "difftime")) {
    return("drtn")
  }
  if (is.data.frame(x)) {
    return("df")
  }
  if (is.object(x)) {
    return(class(x)[[1]])
  }
  switch(
    typeof(x),
    logical = "lgl",
    integer = "int",
    double = "dbl",
    character = "chr",
    complex = "cpl",
    raw = "raw",
    list = "list",
    typeof(x)
  )
}
