#' The representations jupyter.display gives
#'
#' @description
#' `display_methods()` lists the classes jupyter.display represents: the
#' MIME types it represents them as, its approach, and the option that
#' turns it on or off.
#'
#' @section Turning representations on or off:
#' Each representation has an option, `jupyter.display.<name>`, such as
#' `jupyter.display.tables`, and the `jupyter.display` option is for all of
#' them. A representation's own option decides when it is set, and
#' `jupyter.display` otherwise:
#'
#' * `FALSE`: off. Values of its classes show as `print()` writes them, as
#'   without jupyter.display.
#' * `TRUE`: on, also for an opt-in representation while jupyter.display
#'   isn't attached.
#' * Neither set: on, or for an opt-in representation, on while
#'   jupyter.display is attached.
#'
#' ```r
#' # htmltools tags as their HTML source, but tables still on.
#' options(jupyter.display.tags = FALSE)
#'
#' # Every value as print() writes it, but data frames as tables.
#' options(jupyter.display = FALSE, jupyter.display.tables = TRUE)
#' ```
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
#' * an option: the methods ask `display_enabled(<name>)`, which reads it and
#'   `jupyter.display`, and leave everything to `NextMethod()` when it is
#'   off;
#' * an opt-in when the class is one of R's own, such as data frames: on
#'   while jupyter.display is attached, never because another package
#'   loaded it;
#' * a row here. A test checks that the methods registered and the rows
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
#'   * `option`: the option that turns it on or off.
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
      option = paste0("jupyter.display.", name),
      opt_in = representation$opt_in,
      enabled = display_enabled(name),
      topic = name
    )
  })
  do.call(rbind, rows)
}

# The representations, by name: the name is the option's suffix and the help
# topic.
representations <- list(
  tables = list(
    classes = c("data.frame", "matrix"),
    mime_types = c("text/plain", "text/html"),
    approach = paste(
      "HTML table, with the dimensions and column types;",
      "the first and last rows and columns of large ones"
    ),
    opt_in = TRUE
  ),
  tags = list(
    classes = c("shiny.tag", "shiny.tag.list"),
    mime_types = c("text/plain", "text/html"),
    approach = paste(
      "Standalone HTML page, shown isolated,",
      "with its HTML dependencies inlined"
    ),
    opt_in = FALSE
  )
)

# Whether the representation `name` is on: as its option says, or else the
# jupyter.display option, or else always, or while jupyter.display is
# attached for an opt-in one.
display_enabled <- function(name) {
  option <- getOption(paste0("jupyter.display.", name))
  if (is.null(option)) {
    option <- getOption("jupyter.display")
  }
  if (!is.null(option)) {
    return(isTRUE(option))
  }
  !representations[[name]]$opt_in || is_attached()
}

is_attached <- function() {
  "package:jupyter.display" %in% search()
}
