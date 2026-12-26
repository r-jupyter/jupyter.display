#' The representations jupyter.display gives
#'
#' @description
#' `display_methods()` lists the classes jupyter.display represents, and the
#' representations of each, its own and those other packages provide: which
#' one is in use, what it offers, its MIME types, and whether the class is on.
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
#' Another package offers a representation of a class with
#' [display_provide()], and users choose it with [display_use()]. For its own
#' classes, it registers methods for hera's generics, and doesn't need
#' jupyter.display.
#'
#' A class that jupyter.display represents itself has:
#'
#' * methods for both of hera's generics, registered with
#'   `@exportS3Method hera::mime_types` and `@exportS3Method hera::mime_bundle`.
#'   They ask `provider_in_use(<class>, x)`, which follows the settings of
#'   `x`'s subclasses too, and leave everything to `NextMethod()` when there
#'   is none;
#' * `text/plain` left to hera's default method, reached with `NextMethod()`:
#'   the kernel's text, or what `print()` writes;
#' * only the MIME types asked for in `mimetypes` computed;
#' * text from the value escaped before it goes into HTML;
#' * an opt-in when the class is one of R's own, such as data frames: on
#'   while jupyter.display is attached, never because another package
#'   loaded it;
#' * a place in a group of `representations`, with a name for the
#'   representation, a description, and a type and default for each option.
#'   A test checks that the methods registered and the classes listed are the
#'   same, and that each can be turned off.
#'
#' @returns A data frame with a row for each representation of each class,
#'   and columns:
#'   * `class`: the class.
#'   * `provider`: the name of the representation, for [display_use()].
#'   * `package`: the package that provides it, `NA` when it was provided from
#'     the session.
#'   * `used`: whether it is the one in use for the class.
#'   * `mime_types`: the MIME types it gives, when on, comma separated.
#'   * `description`: what it offers.
#'   * `group`: the group of representations the class is in, to turn them on
#'     or off together, as in `display_disable(group = "tables")`, or `NA`.
#'   * `options`: the names of the options of the class, comma separated,
#'     which [display_options()] sets.
#'   * `opt_in`: `TRUE` when, without the option, the class is represented
#'     only while jupyter.display is attached.
#'   * `enabled`: whether the class is represented now.
#'   * `topic`: the help topic of jupyter.display that documents it, or `NA`.
#'
#' @examples
#' display_methods()
#' @export
display_methods <- function() {
  rows <- lapply(represented_classes(), function(class) {
    providers <- class_providers(class)
    group <- class_group(class)
    column <- function(field) {
      vapply(
        providers,
        function(provider) provider[[field]] %||% NA_character_,
        character(1),
        USE.NAMES = FALSE
      )
    }
    package <- column("package")
    data.frame(
      class = class,
      provider = column("name"),
      package = package,
      used = column("name") == used_provider(class),
      mime_types = vapply(
        providers,
        function(provider) {
          paste(c("text/plain", provider$mime_types), collapse = ", ")
        },
        character(1),
        USE.NAMES = FALSE
      ),
      description = column("description"),
      group = group %||% NA_character_,
      opt_in = class_opt_in(class),
      options = paste(names(group_options(class)), collapse = ", "),
      enabled = display_enabled(class),
      topic = ifelse(
        package %in% "jupyter.display",
        group %||% NA_character_,
        NA_character_
      )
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
# `render` gives a bundle for a value, the MIME types and the options.
representations <- list(
  tables = list(
    classes = c("data.frame", "matrix"),
    provider = "table",
    mime_types = "text/html",
    description = paste(
      "HTML table, with the dimensions and column types;",
      "the first and last rows and columns of large ones"
    ),
    opt_in = TRUE,
    render = function(x, mimetypes, options) table_bundle(x, options),
    options = list(
      max_rows = count_option(60L, "The most rows a table shows"),
      max_cols = count_option(20L, "The most columns a table shows")
    )
  ),
  tags = list(
    classes = c("shiny.tag", "shiny.tag.list"),
    provider = "page",
    mime_types = "text/html",
    description = paste(
      "Standalone HTML page, shown isolated,",
      "with its HTML dependencies inlined"
    ),
    opt_in = FALSE,
    render = function(x, mimetypes, options) page_bundle(x)
  ),
  gt = list(
    classes = c("gt_tbl", "gt_group"),
    provider = "page",
    mime_types = "text/html",
    description = "Standalone HTML page, shown isolated",
    opt_in = FALSE,
    render = function(x, mimetypes, options) gt_bundle(x)
  )
)
