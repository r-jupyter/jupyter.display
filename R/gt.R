#' gt tables in notebooks
#'
#' @description
#' Tables made with [gt](https://gt.rstudio.com), and groups of them made with
#' `gt::gt_group()`, are represented as:
#'
#' * `text/plain`: the cells of the table, as gt formats them, or for a group
#'   the number of tables.
#' * `text/html`: a standalone page, which the frontend shows isolated from the
#'   notebook, in an iframe, so that the styles of a table stay its own.
#'
#' Without these methods, printing a gt table opens it in a browser, and the
#' cell shows nothing.
#'
#' `display_disable(group = "gt")` turns them off.
#'
#' @inheritParams hera::mime_bundle
#'
#' @returns
#' * `mime_types()`: `c("text/plain", "text/html")`, or `"text/plain"` when
#'   turned off.
#' * `mime_bundle()`: a list with `data`, the representations named by MIME
#'   type, and `metadata`, with `isolated = TRUE` for `text/html`.
#'
#' @examplesIf requireNamespace("gt", quietly = TRUE)
#' tab <- gt::gt(head(mtcars))
#' hera::mime_types(tab)
#' cat(hera::mime_bundle(tab, "text/plain")$data[["text/plain"]])
#'
#' @name gt
NULL

#' @rdname gt
#' @exportS3Method hera::mime_types
mime_types.gt_tbl <- function(x) {
  provider <- provider_in_use("gt_tbl", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  c("text/plain", provider$mime_types)
}

#' @rdname gt
#' @exportS3Method hera::mime_types
mime_types.gt_group <- function(x) {
  provider <- provider_in_use("gt_group", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  c("text/plain", provider$mime_types)
}

#' @rdname gt
#' @exportS3Method hera::mime_bundle
mime_bundle.gt_tbl <- function(x, mimetypes = mime_types(x), ...) {
  provider <- provider_in_use("gt_tbl", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  # Not NextMethod(): print() opens a browser.
  bundle <- if ("text/plain" %in% mimetypes) {
    hera::mime_bundle(gt_text(x), "text/plain")
  } else {
    empty_bundle()
  }
  provided_bundle(bundle, provider, "gt_tbl", x, mimetypes)
}

#' @rdname gt
#' @exportS3Method hera::mime_bundle
mime_bundle.gt_group <- function(x, mimetypes = mime_types(x), ...) {
  provider <- provider_in_use("gt_group", x)
  if (is.null(provider)) {
    return(NextMethod())
  }
  bundle <- empty_bundle()
  if ("text/plain" %in% mimetypes) {
    bundle$data[["text/plain"]] <- sprintf(
      "A group of gt tables: %d",
      length(gt_tables(x))
    )
  }
  provided_bundle(bundle, provider, "gt_group", x, mimetypes)
}

empty_bundle <- function() {
  list(
    data = stats::setNames(list(), character()),
    metadata = stats::setNames(list(), character())
  )
}

# The cells of a table, a tibble.
gt_text <- function(x) {
  gt::extract_body(x)
}

gt_tables <- function(x) {
  lapply(seq_len(nrow(x$gt_tbls)), function(i) gt::grp_pull(x, which = i))
}

# The representation "page", of gt tables.
gt_bundle <- function(x) {
  tables <- if (inherits(x, "gt_group")) gt_tables(x) else list(x)
  page_bundle(htmltools::tagList(lapply(tables, htmltools::as.tags)))
}
