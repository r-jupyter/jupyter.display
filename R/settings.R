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
#' Classes are those of `display_methods()$class`, such as `"data.frame"`,
#' or their subclasses. A subclass follows its class, unless it has a setting
#' of its own: `display_disable("tbl_df")` shows tibbles as text, and leaves
#' other data frames tables. Off, values of a class show as `print()` writes
#' them, as without jupyter.display.
#'
#' Whether a representation is on is, in order:
#'
#' 1. as `display_enable()` or `display_disable()` set it for the first of
#'    its classes that has a setting, in the order of `class(x)`. `anova` and
#'    `mts` are off unless set, as their `print()` says more than a table;
#' 2. as the `jupyter.display` option says, `TRUE` or `FALSE`, for all
#'    classes;
#' 3. on, or for an opt-in representation (`display_methods()$opt_in`), on
#'    while jupyter.display is attached.
#'
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> Classes, as character
#'   vectors.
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
#' @param old What `display_enable()`, `display_disable()`, `display_reset()`,
#'   [display_options()] or [display_use()] returned.
#' @export
display_restore <- function(old) {
  if (is.logical(old) && !is.null(names(old))) {
    for (class in display_classes(names(old))) {
      the$enabled[[class]] <- old[[class]]
    }
  } else if (is.character(old) && !is.null(names(old))) {
    for (class in display_classes(names(old))) {
      the$use[[class]] <- if (!is.na(old[[class]])) old[[class]]
    }
  } else if (is.list(old) && !is.null(names(old))) {
    for (class in display_classes(names(old))) {
      the$options[[class]] <- utils::modifyList(
        the$options[[class]] %||% list(),
        old[[class]]
      )
    }
  } else {
    stop(
      "`old` must be what a function of jupyter.display returned.",
      call. = FALSE
    )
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
  Filter(
    function(class) identical(class_group(class), group),
    represented_classes()
  )
}

#' Options of representations
#'
#' @description
#' `display_options()` sets options of the representations of classes, for
#' the rest of the session, such as the most rows of a table:
#'
#' ```r
#' display_options(group = "tables", max_rows = 100)
#' ```
#'
#' Without options, it gives the current ones.
#'
#' Each group of representations has its own options, which apply to each of
#' its classes, with their defaults:
#'
#' * `"tables"`: `max_rows`, the most rows a table shows, 60, and `max_cols`,
#'   the most columns, 20. Larger tables show their first and last ones.
#' * `"tags"`: none.
#'
#' `display_methods()$options` lists them. A subclass follows the options of
#' its class, unless it has its own: `display_options("tbl_df", max_rows =
#' 10)` sets them for tibbles only. Without options, it gives those set for
#' a subclass.
#'
#' @inheritParams display_enable
#' @param ... <[`dynamic-dots`][rlang::dyn-dots]> Classes, as
#'   character vectors, unnamed, and options, named. `NULL` gives an option its default again.
#'
#' @returns With options, their previous values, invisibly, as a list by
#'   class: pass it to [display_restore()] to set them back. Without, the
#'   current values, as a list by class.
#'
#' @examples
#' display_options(group = "tables")
#'
#' old <- display_options(group = "tables", max_rows = 10)
#' display_options("matrix", max_cols = 5)
#' display_options(group = "tables")
#' display_restore(old)
#' @export
display_options <- function(..., group = NULL) {
  args <- rlang::list2(...)
  named <- if (is.null(names(args))) {
    rep(FALSE, length(args))
  } else {
    names(args) != ""
  }
  classes <- display_classes(unlist(args[!named]), group = group)
  values <- args[named]

  # The options of a class in a group, with their defaults; those set, for
  # another class.
  current <- lapply(
    stats::setNames(classes, classes),
    function(class) {
      if (is.null(class_group(class))) {
        return(Filter(Negate(is.null), the$options[[class]] %||% list()))
      }
      group_option_values(class)
    }
  )
  if (!length(values)) {
    return(current)
  }

  for (class in classes) {
    unknown <- setdiff(names(values), names(class_options(class)))
    if (length(unknown)) {
      stop(
        sprintf(
          "%s has no option %s. Its options: %s.",
          class,
          paste(unknown, collapse = ", "),
          paste(names(class_options(class)), collapse = ", ") %|% "none"
        ),
        call. = FALSE
      )
    }
  }
  for (name in names(values)) {
    if (!is.null(values[[name]])) {
      check <- class_options(classes[[1]])[[name]]$check
      values[[name]] <- check(values[[name]], name)
    }
  }

  old <- lapply(classes, function(class) {
    lapply(stats::setNames(names(values), names(values)), function(name) {
      the$options[[class]][[name]]
    })
  })
  names(old) <- classes
  for (class in classes) {
    for (name in names(values)) {
      the$options[[class]][name] <- list(values[[name]])
    }
  }
  invisible(old)
}

# State of the session, by class: whether representations are on, their
# options, the provider chosen, and the providers other packages registered.
the <- new.env(parent = emptyenv())
the$enabled <- list()
the$options <- list()
the$use <- list()
the$providers <- list()

# The options of the group of `class`, with their defaults and checks: none
# without a group.
group_options <- function(class) {
  group <- class_group(class)
  if (is.null(group)) {
    return(list())
  }
  representations[[group]]$options %||% list()
}

# Their values for `x`.
group_option_values <- function(class, x = NULL) {
  known <- names(group_options(class))
  lapply(stats::setNames(known, known), function(name) {
    display_option(class, name, x)
  })
}

# The options that can be set for `class`. Without a group, it may have those
# of any: a subclass is represented as one of its parents, or can be.
class_options <- function(class) {
  if (!is.null(class_group(class))) {
    return(group_options(class))
  }
  options <- list()
  for (representation in representations) {
    options[names(representation$options)] <- representation$options
  }
  options
}

# The value of an option for `x`, which the method for `class` represents:
# set for the first of its classes that has it, or else the default.
display_option <- function(class, name, x = NULL) {
  for (cls in lineage(class, x)) {
    value <- the$options[[cls]][[name]]
    if (!is.null(value)) {
      return(value)
    }
  }
  class_options(class)[[name]]$default
}

`%|%` <- function(x, y) if (identical(x, "")) y else x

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

# The classes given, and those of the groups, or all the classes
# represented when none is. Any class can be given: a subclass of a class
# represented, such as "tbl_df", follows its settings unless it has its own.
display_classes <- function(..., group = NULL) {
  classes <- unlist(c(rlang::list2(...), lapply(group, display_group)))
  if (is.null(classes)) {
    return(represented_classes())
  }
  if (!is.character(classes) || anyNA(classes) || any(classes == "")) {
    stop("Classes must be strings, such as \"data.frame\".", call. = FALSE)
  }
  unique(classes)
}

# The classes that jupyter.display has methods for.
own_classes <- function() {
  unlist(lapply(representations, `[[`, "classes"), use.names = FALSE)
}

# These, and those that only other packages represent.
represented_classes <- function() {
  union(own_classes(), names(the$providers))
}

# The group of a class: that of jupyter.display's own, or the one a provider
# made it join (`use`). NULL without one.
class_group <- function(class) {
  for (group in names(representations)) {
    if (class %in% representations[[group]]$classes) {
      return(group)
    }
  }
  for (provider in the$providers[[class]]) {
    if (!is.null(provider$group)) {
      return(provider$group)
    }
  }
  NULL
}

# Whether a class is represented only while jupyter.display is attached.
# Always for those of other packages: loading them changes nothing.
class_opt_in <- function(class) {
  !class %in% own_classes() || representations[[class_group(class)]]$opt_in
}

# The name of the provider chosen for a class, or its default.
used_provider <- function(class) {
  providers <- names(class_providers(class))
  chosen <- the$use[[class]]
  if (!is.null(chosen) && chosen %in% providers) chosen else providers[[1L]]
}

# Whether the representation of `x` by the method for `class` is on: as
# display_enable() or display_disable() set it for the first of its classes
# that has a setting, or else the jupyter.display option, or else always, or
# while jupyter.display is attached for an opt-in one.
display_enabled <- function(class, x = NULL) {
  setting <- NA
  for (cls in lineage(class, x)) {
    setting <- the$enabled[[cls]] %||% NA
    if (is.na(setting) && cls %in% text_classes) {
      setting <- FALSE
    }
    if (!is.na(setting)) {
      break
    }
  }
  if (is.na(setting)) {
    setting <- getOption("jupyter.display", NA)
  }
  if (isTRUE(setting) || isFALSE(setting)) {
    return(setting)
  }
  !class_opt_in(class) || is_attached()
}

# Subclasses whose print() says more than their table, off unless turned on:
# the heading and significance codes of anova(), the dates of time series.
text_classes <- c("anova", "mts")

# The classes whose settings apply to `x`, represented by the method for
# `class`: its own, most specific first, then `class`.
lineage <- function(class, x = NULL) {
  unique(c(if (!is.null(x)) class(x), class))
}

is_attached <- function() {
  "package:jupyter.display" %in% search()
}
