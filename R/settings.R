#' Turn representations on or off
#'
#' @description
#' * `display_enable()` turns the representations of classes on,
#'   `display_disable()` off, for the rest of the session.
#' * `display_reset()` gives them their default again, and
#'   `display_restore()` the settings they had.
#' * `display_group()` gives the classes of a group of representations, such
#'   as `"tables"`, which the `group` argument turns on or off together.
#'
#' Classes are those of `display_methods()$class`, such as `"data.frame"`.
#' A subclass follows its class: tibbles are data frames. Off, values of a
#' class show as `print()` writes them, as without jupyter.display.
#'
#' Whether a representation is on is, in order:
#'
#' 1. as `display_enable()` or `display_disable()` set it for its class;
#' 2. as the `jupyter.display` option says, `TRUE` or `FALSE`, for all
#'    classes;
#' 3. on, or for an opt-in representation (`display_methods()$opt_in`), on
#'    while jupyter.display is attached.
#'
#' @param ... Classes, as character vectors.
#' @param group Groups of classes, as in `display_methods()$group`, such as
#'   `"tables"`. Without classes or groups, all classes.
#'
#' @returns
#' * `display_enable()`, `display_disable()`, `display_reset()`: the
#'   previous settings of the classes, invisibly, as a named logical vector,
#'   `NA` for those that had none. Pass them to `display_restore()` to set
#'   them back.
#' * `display_group()`: a character vector of classes.
#'
#' @examples
#' # htmltools tags as their HTML source, but data frames still tables.
#' old <- display_disable(group = "tags")
#' display_methods()[c("class", "group", "enabled")]
#' display_restore(old)
#'
#' # Every value as print() writes it, but data frames as tables.
#' old <- options(jupyter.display = FALSE)
#' display_enable("data.frame")
#' display_methods()[c("class", "group", "enabled")]
#' display_reset()
#' options(old)
#' @export
display_enable <- function(..., group = NULL) {
  display_set(display_classes(..., group = group), TRUE)
}

#' @rdname display_enable
#' @export
display_disable <- function(..., group = NULL) {
  display_set(display_classes(..., group = group), FALSE)
}

#' @rdname display_enable
#' @export
display_reset <- function(..., group = NULL) {
  display_set(display_classes(..., group = group), NA)
}

#' @rdname display_enable
#' @param old Settings returned by `display_enable()`, `display_disable()`
#'   or `display_reset()`.
#' @export
display_restore <- function(old) {
  if (!is.logical(old) || is.null(names(old))) {
    stop(
      "`old` must be what `display_enable()` or `display_disable()` returned.",
      call. = FALSE
    )
  }
  for (class in display_classes(names(old))) {
    the$enabled[[class]] <- old[[class]]
  }
  invisible(old)
}

#' @rdname display_enable
#' @export
display_group <- function(group) {
  if (
    !is.character(group) ||
      length(group) != 1L ||
      !group %in% names(representations)
  ) {
    stop(
      sprintf(
        "`group` must be one of %s.",
        paste0('"', names(representations), '"', collapse = ", ")
      ),
      call. = FALSE
    )
  }
  representations[[group]]$classes
}

#' The size of tables
#'
#' `display_table_limits()` sets the most rows and columns a table shows,
#' for the rest of the session. Larger tables show their first and last
#' ones.
#'
#' @param rows,cols The most rows and columns, at least 1. `NULL` keeps the
#'   current limit.
#'
#' @returns The previous limits, invisibly, as a list with `rows` and
#'   `cols`; visibly when called without arguments.
#'
#' @examples
#' display_table_limits()
#' old <- display_table_limits(rows = 10)
#' display_table_limits(old$rows, old$cols)
#' @export
display_table_limits <- function(rows = NULL, cols = NULL) {
  old <- the$limits
  if (is.null(rows) && is.null(cols)) {
    return(old)
  }
  if (!is.null(rows)) {
    the$limits$rows <- check_limit(rows, "rows")
  }
  if (!is.null(cols)) {
    the$limits$cols <- check_limit(cols, "cols")
  }
  invisible(old)
}

# State of the session: the settings of representations, by class, and the
# limits of tables.
the <- new.env(parent = emptyenv())
the$enabled <- list()
the$limits <- list(rows = 60L, cols = 20L)

display_set <- function(classes, value) {
  old <- vapply(
    classes,
    function(class) the$enabled[[class]] %||% NA,
    logical(1)
  )
  for (class in classes) {
    the$enabled[[class]] <- value
  }
  invisible(old)
}

# The classes represented, those of the groups too, all of them when none
# is given.
display_classes <- function(..., group = NULL) {
  classes <- c(..., unlist(lapply(group, display_group)))
  known <- represented_classes()
  if (is.null(classes)) {
    return(known)
  }
  unknown <- setdiff(classes, known)
  if (!is.character(classes) || length(unknown)) {
    stop(
      sprintf(
        "jupyter.display doesn't represent %s. It represents %s.",
        paste(unknown, collapse = ", "),
        paste(known, collapse = ", ")
      ),
      call. = FALSE
    )
  }
  unique(classes)
}

represented_classes <- function() {
  unlist(lapply(representations, `[[`, "classes"), use.names = FALSE)
}

# The group of a class.
class_group <- function(class) {
  for (group in names(representations)) {
    if (class %in% representations[[group]]$classes) {
      return(group)
    }
  }
  stop(sprintf("Unknown class: %s.", class), call. = FALSE)
}

check_limit <- function(value, arg) {
  if (
    !is.numeric(value) ||
      length(value) != 1L ||
      is.na(value) ||
      value < 1
  ) {
    stop(sprintf("`%s` must be a number, at least 1.", arg), call. = FALSE)
  }
  as.integer(value)
}

# Whether the representation of `class` is on: as set by display_enable()
# or display_disable(), or else the jupyter.display option, or else always,
# or while jupyter.display is attached for an opt-in one.
display_enabled <- function(class) {
  setting <- the$enabled[[class]] %||% NA
  if (is.na(setting)) {
    setting <- getOption("jupyter.display", NA)
  }
  if (isTRUE(setting) || isFALSE(setting)) {
    return(setting)
  }
  !representations[[class_group(class)]]$opt_in || is_attached()
}

is_attached <- function() {
  "package:jupyter.display" %in% search()
}
