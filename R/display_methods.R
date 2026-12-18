#' The representations jupyter.display gives
#'
#' @description
#' `display_methods()` lists the classes jupyter.display represents: the
#' MIME types it represents them as, its approach, and whether it is on.
#'
#' @section Turning representations on or off:
#' [display_disable()] turns the representations of classes off, and
#' [display_enable()] on, by class or by group.
#' `options(jupyter.display = FALSE)` turns them all off, unless turned on
#' by class.
#'
#' The kernel shows a value richly only through `mime_bundle()` methods:
#' packages that give classes their own, such as jupyter.htmlwidgets, have
#' their own ways to turn them off.
#'
#' @section Adding a representation:
#' A class joins jupyter.display with:
#'
#' * methods for both of hera's generics, registered with
#'   `@exportS3Method hera::mime_types` and `@exportS3Method hera::mime_bundle`;
#' * `text/plain` left to hera's default method, reached with `NextMethod()`:
#'   the kernel's text, or what `print()` writes;
#' * only the MIME types asked for in `mimetypes` computed;
#' * text from the value escaped before it goes into HTML;
#' * a switch: the methods ask `display_enabled(<class>, x)`, which follows
#'   the settings of `x`'s subclasses too, and leave everything to
#'   `NextMethod()` when it is off; options, likewise, with
#'   `display_option(<class>, <name>, x)`;
#' * an opt-in when the class is one of R's own, such as data frames: on
#'   while jupyter.display is attached, never because another package
#'   loaded it;
#' * a row here, with a name for the representation, as frontends offer it,
#'   and a description, type and default for each option. A test checks that the methods registered and the rows
#'   listed are the same classes, and that each can be turned off.
#'
#' A package that represents its own classes doesn't need jupyter.display:
#' it registers methods for hera's generics itself.
#'
#' @returns A data frame with a row for each class, and columns:
#'   * `class`: the class.
#'   * `mime_types`: the MIME types it is represented as, when on, comma
#'     separated.
#'   * `approach`: how.
#'   * `group`: the group of representations it is in, to turn them on or
#'     off together, as in `display_disable(group = "tables")`.
#'   * `options`: the names of its options, comma separated, which
#'     [display_options()] sets.
#'   * `opt_in`: `TRUE` when, without the option, it is on only while
#'     jupyter.display is attached.
#'   * `enabled`: whether it is on now.
#'   * `topic`: the help topic that documents it.
#'
#' @examples
#' display_methods()
#' @export
display_methods <- function() {
  rows <- lapply(names(representations), function(name) {
    representation <- representations[[name]]
    data.frame(
      class = representation$classes,
      mime_types = paste(representation$mime_types, collapse = ", "),
      approach = representation$approach,
      group = name,
      opt_in = representation$opt_in,
      options = paste(names(representation$options), collapse = ", "),
      enabled = vapply(representation$classes, display_enabled, logical(1)),
      topic = name
    )
  })
  do.call(rbind, rows)
}

# An option of representations that is a number, at least 1. Defined before
# `representations`, which uses it when the package is built.
count_option <- function(default, description) {
  list(
    default = default,
    description = description,
    type = "integer",
    minimum = 1L,
    check = function(value, name) {
      if (
        !is.numeric(value) ||
          length(value) != 1L ||
          is.na(value) ||
          value < 1
      ) {
        stop(sprintf("`%s` must be a number, at least 1.", name), call. = FALSE)
      }
      as.integer(value)
    }
  )
}

# The groups of representations, by name: the name is their help topic.
representations <- list(
  tables = list(
    classes = c("data.frame", "matrix"),
    provider = "table",
    mime_types = c("text/plain", "text/html"),
    approach = paste(
      "HTML table, with the dimensions and column types;",
      "the first and last rows and columns of large ones"
    ),
    opt_in = TRUE,
    options = list(
      max_rows = count_option(60L, "The most rows a table shows"),
      max_cols = count_option(20L, "The most columns a table shows")
    )
  ),
  tags = list(
    classes = c("shiny.tag", "shiny.tag.list"),
    provider = "page",
    mime_types = c("text/plain", "text/html"),
    approach = paste(
      "Standalone HTML page, shown isolated,",
      "with its HTML dependencies inlined"
    ),
    opt_in = FALSE
  )
)
