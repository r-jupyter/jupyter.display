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
#' These are methods of [hera::mime_bundle()] and [hera::mime_types()],
#' registered when jupyter.display is loaded.
#'
#' @section Opt in:
#' Tables change how every data frame shows, which is what attaching
#' jupyter.display, or jupyter, is for. A package that loads jupyter.display
#' without attaching it doesn't change them. The `jupyter.display.tables`
#' option decides instead, when it is set:
#'
#' * `TRUE`: tables, whether jupyter.display is attached or not.
#' * `FALSE`: text only, as `print()` writes it.
#'
#' @section Options:
#' * `jupyter.display.max_rows`: the most rows a table shows, 60 by default.
#' * `jupyter.display.max_cols`: the most columns a table shows, 20 by
#'   default.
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
#' withr::with_options(list(jupyter.display.tables = TRUE), {
#'   bundle <- hera::mime_bundle(head(mtcars, 3))
#'   cat(bundle$data[["text/html"]])
#' })
#'
#' @name tables
NULL

#' @rdname tables
#' @exportS3Method hera::mime_types
mime_types.data.frame <- function(x) {
  if (tables_enabled()) c("text/plain", "text/html") else NextMethod()
}

#' @rdname tables
#' @exportS3Method hera::mime_types
mime_types.matrix <- function(x) {
  if (tables_enabled()) c("text/plain", "text/html") else NextMethod()
}

#' @rdname tables
#' @exportS3Method hera::mime_bundle
mime_bundle.data.frame <- function(x, mimetypes = mime_types(x), ...) {
  bundle <- NextMethod()
  if (tables_enabled() && "text/html" %in% mimetypes) {
    bundle$data[["text/html"]] <- data_frame_html(x)
  }
  bundle
}

#' @rdname tables
#' @exportS3Method hera::mime_bundle
mime_bundle.matrix <- function(x, mimetypes = mime_types(x), ...) {
  bundle <- NextMethod()
  if (tables_enabled() && "text/html" %in% mimetypes) {
    bundle$data[["text/html"]] <- matrix_html(x)
  }
  bundle
}

# Tables are on when the option says so, or else when jupyter.display is
# attached.
tables_enabled <- function() {
  option <- getOption("jupyter.display.tables")
  if (!is.null(option)) {
    return(isTRUE(option))
  }
  is_attached()
}

is_attached <- function() {
  "package:jupyter.display" %in% search()
}

data_frame_html <- function(x) {
  rows <- truncated(nrow(x), table_limit("max_rows", 60L))
  cols <- truncated(ncol(x), table_limit("max_cols", 20L))

  cells <- matrix(
    character(),
    nrow = length(rows$index),
    ncol = length(cols$index)
  )
  for (j in seq_along(cols$index)) {
    cells[, j] <- format_column(slice_rows(x[[cols$index[j]]], rows$index))
  }

  # tibbles have no row names, and print() of a data frame shows them.
  row_names <- if (!inherits(x, "tbl")) {
    with_gap(rownames(x)[rows$index], rows$gap, vertical_ellipsis)
  }
  kind <- if (inherits(x, "tbl_df")) "A tibble" else "A data frame"

  html_table(
    cells = with_gaps(cells, rows$gap, cols$gap),
    caption = paste0(kind, ": ", dimensions(x)),
    header = with_gap(names(x)[cols$index], cols$gap, horizontal_ellipsis),
    types = with_gap(
      sprintf("<%s>", vapply(unclass(x)[cols$index], type_abbr, "")),
      cols$gap,
      ""
    ),
    row_names = row_names
  )
}

matrix_html <- function(x) {
  rows <- truncated(nrow(x), table_limit("max_rows", 60L))
  cols <- truncated(ncol(x), table_limit("max_cols", 20L))

  values <- x[rows$index, cols$index, drop = FALSE]
  cells <- matrix(character(), nrow = nrow(values), ncol = ncol(values))
  cells[] <- if (is.character(values)) {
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

# An HTML table of `cells`, a character matrix of text, escaped here.
# `header` and `types` have an element for each column, `row_names` for each
# row; NULL leaves them out.
html_table <- function(
  cells,
  caption,
  header = NULL,
  types = NULL,
  row_names = NULL
) {
  escape <- function(x) htmltools::htmlEscape(x)
  corner <- if (!is.null(row_names)) "<th></th>"

  head_row <- function(x) {
    paste0(
      "<tr>",
      corner,
      paste0('<th scope="col">', escape(x), "</th>", collapse = ""),
      "</tr>"
    )
  }

  thead <- if (!is.null(header) || !is.null(types)) {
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
        paste0("<td>", escape(cells[i, ]), "</td>", collapse = ""),
        "</tr>"
      )
    },
    character(1)
  )

  paste0(
    '<table class="dataframe">\n',
    "<caption>",
    escape(caption),
    "</caption>\n",
    thead,
    "<tbody>\n",
    paste0(body_rows, "\n", collapse = ""),
    "</tbody>\n",
    "</table>"
  )
}

# The limit set by the option `jupyter.display.<name>`.
table_limit <- function(name, default) {
  option <- paste0("jupyter.display.", name)
  value <- getOption(option, default)
  if (
    !is.numeric(value) ||
      length(value) != 1L ||
      is.na(value) ||
      value < 1
  ) {
    stop(
      sprintf("The option `%s` must be a number, at least 1.", option),
      call. = FALSE
    )
  }
  as.integer(value)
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
  if (is.data.frame(x) || is.matrix(x)) {
    values <- as.matrix(format(x))
    return(unname(apply(values, 1, paste, collapse = ", ")))
  }
  if (is.list(x)) {
    return(vapply(x, format_list_element, character(1), USE.NAMES = FALSE))
  }
  if (is.character(x) && !is.object(x)) {
    return(ifelse(is.na(x), "NA", x))
  }
  trimws(format(x))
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
