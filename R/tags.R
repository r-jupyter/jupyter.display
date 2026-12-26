#' htmltools tags in notebooks
#'
#' @description
#' Tags and tag lists of [htmltools](https://rstudio.github.io/htmltools/),
#' and what is built on them, are represented as:
#'
#' * `text/plain`: their HTML source, as `print()` shows it.
#' * `text/html`: a standalone page, with the tags' HTML dependencies, which
#'   the frontend shows isolated from the notebook, in an iframe.
#'
#' The notebook cannot reach files in the R library, so the scripts and
#' stylesheets of dependencies are inlined in the page as data URIs.
#' Dependencies served from a URL keep it.
#'
#' These are methods of [hera::mime_bundle()] and [hera::mime_types()],
#' registered when jupyter.display is loaded. `display_disable(group = "tags")`
#' turns them off: tags then show as their HTML source, as text.
#'
#' @inheritParams hera::mime_bundle
#'
#' @returns
#' * `mime_types()`: `c("text/plain", "text/html")`, or `"text/plain"` when
#'   turned off.
#' * `mime_bundle()`: a list with `data`, the representations named by MIME
#'   type, and `metadata`, with `isolated = TRUE` for `text/html`.
#'
#' @examples
#' tag <- htmltools::tags$p("Hello ", htmltools::tags$b("world"))
#' hera::mime_types(tag)
#' bundle <- hera::mime_bundle(tag)
#' cat(bundle$data[["text/html"]])
#'
#' @name tags
NULL

#' @rdname tags
#' @exportS3Method hera::mime_types
mime_types.shiny.tag <- function(x) {
  provider <- provider_in_use("shiny.tag", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  c("text/plain", provider$mime_types)
}

#' @rdname tags
#' @exportS3Method hera::mime_types
mime_types.shiny.tag.list <- function(x) {
  provider <- provider_in_use("shiny.tag.list", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  c("text/plain", provider$mime_types)
}

#' @rdname tags
#' @exportS3Method hera::mime_bundle
mime_bundle.shiny.tag <- function(x, mimetypes = mime_types(x), ...) {
  provider <- provider_in_use("shiny.tag", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  if (htmltools::is.browsable(x)) {
    # print() would open them in a browser, and write nothing.
    return(hera::mime_bundle(htmltools::browsable(x, FALSE), mimetypes))
  }
  bundle <- NextMethod(mimetypes = intersect(mimetypes, "text/plain"))
  provided_bundle(bundle, provider, "shiny.tag", x, mimetypes)
}

#' @rdname tags
#' @exportS3Method hera::mime_bundle
mime_bundle.shiny.tag.list <- function(x, mimetypes = mime_types(x), ...) {
  provider <- provider_in_use("shiny.tag.list", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  if (htmltools::is.browsable(x)) {
    # print() would open them in a browser, and write nothing.
    return(hera::mime_bundle(htmltools::browsable(x, FALSE), mimetypes))
  }
  bundle <- NextMethod(mimetypes = intersect(mimetypes, "text/plain"))
  provided_bundle(bundle, provider, "shiny.tag.list", x, mimetypes)
}

# The representation "page", of htmltools tags.
page_bundle <- function(x) {
  list(
    data = list("text/html" = html_page(x)),
    metadata = list("text/html" = list(isolated = TRUE))
  )
}

html_page <- function(x) {
  rendered <- htmltools::renderTags(x)
  dependencies <- vapply(
    rendered$dependencies,
    html_dependency_tags,
    character(1)
  )

  valid_utf8(paste(
    "<!doctype html>",
    "<html>",
    "<head>",
    '<meta charset="utf-8">',
    paste(dependencies, collapse = "\n"),
    as.character(rendered$head),
    "</head>",
    "<body>",
    as.character(rendered$html),
    "</body>",
    "</html>",
    sep = "\n"
  ))
}

# Script and stylesheet tags for an HTML dependency. Files are inlined as
# data URIs, since the notebook cannot reach the R library; dependencies
# served from a URL keep it.
html_dependency_tags <- function(dependency) {
  source <- function(file) {
    if (!is.null(dependency$src$file)) {
      path <- file.path(dependency$src$file, file)
      list(path = path)
    } else if (!is.null(dependency$src$href)) {
      list(url = paste(dependency$src$href, file, sep = "/"))
    } else {
      NULL
    }
  }

  uri <- function(file, mime) {
    src <- source(file)
    if (is.null(src)) {
      return(NULL)
    }
    if (!is.null(src$url)) {
      return(src$url)
    }
    bytes <- readBin(src$path, raw(), file.info(src$path)$size)
    paste0("data:", mime, ";base64,", base64enc::base64encode(bytes))
  }

  # Script and stylesheet entries are file names, or lists with the file
  # name in `src` or `href` and other attributes, such as `type`.
  entry_file <- function(entry, field) {
    if (is.list(entry)) entry[[field]] else entry
  }

  entry_attributes <- function(entry, field) {
    if (!is.list(entry)) {
      return("")
    }
    attributes <- entry[setdiff(names(entry), field)]
    paste0(
      sprintf(' %s="%s"', names(attributes), unlist(attributes)),
      collapse = ""
    )
  }

  scripts <- vapply(
    as.list(dependency$script),
    function(entry) {
      src <- uri(entry_file(entry, "src"), "application/javascript")
      if (is.null(src)) {
        return("")
      }
      sprintf(
        '<script src="%s"%s></script>',
        src,
        entry_attributes(entry, "src")
      )
    },
    character(1)
  )

  stylesheets <- vapply(
    as.list(dependency$stylesheet),
    function(entry) {
      href <- uri(entry_file(entry, "href"), "text/css")
      if (is.null(href)) {
        return("")
      }
      sprintf(
        '<link href="%s" rel="stylesheet"%s />',
        href,
        entry_attributes(entry, "href")
      )
    },
    character(1)
  )

  paste(c(scripts, stylesheets), collapse = "\n")
}
