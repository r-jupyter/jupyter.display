#' Offer another representation of a class
#'
#' @description
#' Packages offer representations of classes they don't own, such as data
#' frames as interactive tables, with `display_provide()`. Users choose one
#' with [display_use()], and [display_methods()] lists them.
#'
#' Two packages that register `mime_bundle()` methods for the same class
#' replace each other's, in the order they are loaded. With providers,
#' jupyter.display has the only method, and the user decides.
#'
#' @section From a package:
#' A package calls `display_provide()` when it is loaded. With
#' jupyter.display in its `Suggests`, it does so whichever of the two is
#' loaded first:
#'
#' ```r
#' .onLoad <- function(libname, pkgname) {
#'   provide <- function(...) {
#'     jupyter.display::display_provide(
#'       "data.frame",
#'       name = "reactable",
#'       description = "Interactive table: sort, filter and page through the rows",
#'       mime_bundle = function(x, mimetypes, ...) {
#'         list(data = list("text/html" = reactable_html(x)))
#'       }
#'     )
#'   }
#'   if (isNamespaceLoaded("jupyter.display")) {
#'     provide()
#'   }
#'   setHook(packageEvent("jupyter.display", "onLoad"), provide)
#' }
#' ```
#'
#' Loading the package changes nothing for classes jupyter.display
#' represents itself: they keep its representation until the user chooses
#' another.
#'
#' For a class of its own, a package registers methods for hera's generics,
#' [hera::mime_bundle()] and [hera::mime_types()], and doesn't need
#' jupyter.display. `display_provide()` leaves such a class to its methods,
#' with a warning.
#'
#' @section Classes jupyter.display doesn't represent:
#' A class can be one that jupyter.display doesn't represent, such as an
#' Arrow table. The first representation provided for it is then its default,
#' while jupyter.display is attached, as for data frames.
#'
#' With `use`, the class joins a group of representations: its values are
#' converted by `as`, then represented as jupyter.display does, with the
#' options of the group. It is turned on or off with the group.
#'
#' ```r
#' display_provide(
#'   "arrow_table",
#'   name = "table",
#'   description = "HTML table, like data frames",
#'   use = "table",
#'   as = as.data.frame
#' )
#' ```
#'
#' When the class extends one that jupyter.display represents, as `sf` does
#' `data.frame`, the representation provided for it comes first, being more
#' specific. `display_use("sf", "table")` chooses that of data frames.
#'
#' @param class The class, or several, as a character vector.
#' @param name The name of the representation, unique for the class.
#' @param description What it offers, in a sentence, for users who choose
#'   among them.
#' @param mime_bundle A function of `x`, the value, `mimetypes`, the MIME
#'   types to compute, among `mime_types`, and `...`. It returns a list with
#'   `data`, the representations named by MIME type, and optionally
#'   `metadata`, as [hera::mime_bundle()] does. It escapes the text of values
#'   it puts in HTML.
#'
#'   `...` has `options`, the options of the class as a list, such as
#'   `max_rows` for data frames, and is for arguments added later.
#' @param mime_types The MIME types it gives. `text/plain` isn't one: it is
#'   always what `print()` writes.
#' @param use Instead of `mime_bundle`, the name of a representation of
#'   jupyter.display: `"table"` or `"page"`.
#' @param as With `use`, a function that converts a value to what that
#'   representation takes: a data frame or a matrix for `"table"`, htmltools
#'   tags for `"page"`.
#' @param package The package that provides it: by default, the one that
#'   calls `display_provide()`.
#'
#' @returns `TRUE`, invisibly, or `FALSE` when a class has methods of its own.
#'
#' @examples
#' display_provide(
#'   "data.frame",
#'   name = "names",
#'   description = "Only the names of the columns",
#'   mime_bundle = function(x, mimetypes, ...) {
#'     names <- htmltools::htmlEscape(toString(names(x)))
#'     list(data = list("text/html" = paste0("<p>", names, "</p>")))
#'   }
#' )
#' old <- display_use("data.frame", "names")
#' display_methods()[c("class", "provider", "used")]
#' display_restore(old)
#' @export
display_provide <- function(
  class,
  name,
  description,
  mime_bundle = NULL,
  mime_types = "text/html",
  use = NULL,
  as = identity,
  package = utils::packageName(parent.frame())
) {
  force(package)
  check_classes(class)
  check_string(name, "name")
  check_string(description, "description")
  if (is.null(mime_bundle) == is.null(use)) {
    stop("Give either `mime_bundle` or `use`.", call. = FALSE)
  }

  group <- NULL
  if (is.null(use)) {
    if (!is.function(mime_bundle) || !"..." %in% names(formals(mime_bundle))) {
      stop(
        "`mime_bundle` must be a function of `x`, `mimetypes` and `...`.",
        call. = FALSE
      )
    }
    if (
      !is.character(mime_types) ||
        !length(mime_types) ||
        anyNA(mime_types) ||
        "text/plain" %in% mime_types
    ) {
      stop(
        "`mime_types` must be MIME types other than text/plain.",
        call. = FALSE
      )
    }
    render <- function(x, mimetypes, options) {
      mime_bundle(x, mimetypes, options = options)
    }
  } else {
    group <- provider_group(use)
    if (!is.function(as)) {
      stop("`as` must be a function.", call. = FALSE)
    }
    mime_types <- representations[[group]]$mime_types
    render <- function(x, mimetypes, options) {
      representations[[group]]$render(as(x), mimetypes, options)
    }
  }

  provider <- list(
    name = name,
    package = package,
    description = description,
    mime_types = mime_types,
    group = group,
    render = render
  )
  for (cls in class) {
    check_new_provider(cls, provider)
  }
  registered <- vapply(class, register_methods, logical(1))
  for (cls in class[registered]) {
    the$providers[[cls]][[name]] <- provider
  }
  invisible(all(registered))
}

#' Choose the representation of a class
#'
#' @description
#' Several packages may offer representations of the same class, such as data
#' frames as interactive tables: `display_methods()` lists them.
#' `display_use()` chooses one, for the rest of the session.
#'
#' A subclass follows its class, unless a representation is chosen for it:
#' `display_use("tbl_df", "reactable")` is for tibbles only.
#'
#' It doesn't turn representations on: see [display_enable()].
#'
#' @param class The class, or several, as a character vector: those of
#'   `display_methods()$class`, or their subclasses.
#' @param provider The name of the representation, as in
#'   `display_methods()$provider`, or `NULL` for the default one.
#'
#' @returns The previous choices, invisibly, as a named character vector,
#'   `NA` for classes that had none. Pass it to [display_restore()] to set
#'   them back.
#'
#' @seealso [display_provide()], to offer a representation.
#'
#' @examples
#' old <- display_use("data.frame", "table")
#' display_restore(old)
#' @export
display_use <- function(class, provider) {
  check_classes(class)
  classes <- unique(class)
  if (!is.null(provider)) {
    check_provider(classes, provider)
  }
  old <- vapply(
    classes,
    function(cls) the$use[[cls]] %||% NA_character_,
    character(1)
  )
  for (cls in classes) {
    the$use[[cls]] <- provider
  }
  invisible(old)
}

check_classes <- function(class) {
  if (
    !is.character(class) || !length(class) || anyNA(class) || any(class == "")
  ) {
    stop("Classes must be strings, such as \"data.frame\".", call. = FALSE)
  }
}

check_string <- function(x, name) {
  if (!is_string(x) || x == "") {
    stop(sprintf("`%s` must be a string.", name), call. = FALSE)
  }
}

# A name is for one representation of a class. The package that provided it
# can provide it again, as when it is loaded again.
check_new_provider <- function(class, provider) {
  other <- class_providers(class)[[provider$name]]
  if (!is.null(other) && !identical(other$package, provider$package)) {
    stop(
      sprintf(
        "%s already has a provider %s, from %s.",
        class,
        provider$name,
        other$package %||% "the session"
      ),
      call. = FALSE
    )
  }
}

# The classes can use the provider. Which class represents a subclass
# depends on its values' other classes, so any provider is accepted for it.
check_provider <- function(classes, provider) {
  if (!is_string(provider)) {
    stop("`provider` must be a string.", call. = FALSE)
  }
  for (class in classes) {
    providers <- if (class %in% own_classes()) {
      names(class_providers(class))
    } else {
      unique(unlist(lapply(
        c(class, represented_classes()),
        function(cls) names(class_providers(cls))
      )))
    }
    if (!provider %in% providers) {
      stop(
        sprintf(
          "%s has no provider %s. Its providers: %s.",
          class,
          provider,
          paste(providers, collapse = ", ")
        ),
        call. = FALSE
      )
    }
  }
}

# The group whose representation has this name.
provider_group <- function(name) {
  names <- vapply(representations, `[[`, "", "provider")
  if (!is_string(name) || !name %in% names) {
    stop(
      sprintf(
        "`use` must be one of %s.",
        paste0('"', names, '"', collapse = ", ")
      ),
      call. = FALSE
    )
  }
  names(names)[names == name]
}

# The providers of a class, by name: jupyter.display's first, then in the
# order they were registered. The first is the default.
class_providers <- function(class) {
  own <- list()
  if (class %in% own_classes()) {
    group <- class_group(class)
    representation <- representations[[group]]
    own[[representation$provider]] <- list(
      name = representation$provider,
      package = "jupyter.display",
      description = representation$description,
      mime_types = representation$mime_types,
      group = group,
      render = representation$render
    )
  }
  c(own, the$providers[[class]])
}

# The provider that the method for `class` uses for `x`, or NULL when it
# leaves `x` to the next method: when the representation is off, or when the
# one chosen is that of a class `x` also has, further in class(x).
#
# It is the one chosen for the first of the classes of `x`, up to `class`,
# that has a choice this method can follow, or else the default.
provider_in_use <- function(class, x = NULL) {
  providers <- class_providers(class)
  if (!length(providers) || !display_enabled(class, x)) {
    return(NULL)
  }
  classes <- lineage(class, x)
  position <- match(class, classes)
  after <- classes[-seq_len(position)]
  for (cls in classes[seq_len(position)]) {
    name <- the$use[[cls]]
    if (is.null(name)) {
      next
    }
    if (name %in% names(providers)) {
      return(providers[[name]])
    }
    if (any(vapply(after, has_provider, logical(1), name = name))) {
      return(NULL)
    }
  }
  providers[[1L]]
}

has_provider <- function(class, name) {
  name %in% names(class_providers(class))
}

# Adds what `provider` gives for `x` to `bundle`, which has its text/plain:
# only the MIME types asked for, among those it declares.
provided_bundle <- function(bundle, provider, class, x, mimetypes) {
  types <- intersect(mimetypes, provider$mime_types)
  if (!length(types)) {
    return(bundle)
  }
  provided <- provider$render(x, types, group_option_values(class, x))
  if (!is.list(provided) || !is.list(provided$data)) {
    stop(
      sprintf(
        "The provider %s of %s must return a list with `data`, a list.",
        provider$name,
        class
      ),
      call. = FALSE
    )
  }
  for (type in types) {
    bundle$data[[type]] <- provided$data[[type]]
    bundle$metadata[[type]] <- provided$metadata[[type]]
  }
  bundle
}

# Methods for a class that jupyter.display doesn't represent itself, which
# do what those of its own classes do.
provided_methods <- function(class) {
  list(
    mime_types = function(x) {
      provider <- provider_in_use(class, x)
      if (is.null(provider)) {
        return(NextMethod())
      }
      c("text/plain", provider$mime_types)
    },
    mime_bundle = function(x, mimetypes = mime_types(x), ...) {
      provider <- provider_in_use(class, x)
      if (is.null(provider)) {
        return(NextMethod())
      }
      bundle <- NextMethod(mimetypes = intersect(mimetypes, "text/plain"))
      provided_bundle(bundle, provider, class, x, mimetypes)
    }
  )
}

# Registers methods for a class on hera's generics, unless jupyter.display
# has them already. Methods that another package registered stay: it owns the
# class. FALSE, with a warning, in that case.
register_methods <- function(class) {
  if (class %in% own_classes()) {
    return(TRUE)
  }
  ns <- asNamespace("hera")
  current <- utils::getS3method(
    "mime_bundle",
    class,
    optional = TRUE,
    envir = ns
  )
  if (!is.null(current)) {
    if (identical(topenv(environment(current)), topenv())) {
      return(TRUE)
    }
    warning(
      sprintf(
        "%s has its own mime_bundle() method, which jupyter.display leaves.",
        class
      ),
      call. = FALSE
    )
    return(FALSE)
  }
  methods <- provided_methods(class)
  for (generic in names(methods)) {
    registerS3method(generic, class, methods[[generic]], envir = ns)
  }
  TRUE
}
