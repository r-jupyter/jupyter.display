local_tables <- function(on = TRUE, .local_envir = parent.frame()) {
  local_display(on, group = "tables", .local_envir = .local_envir)
}

test_that("data frames stay text unless tables are on", {
  local_tables(FALSE)
  x <- data.frame(x = 1:2)

  expect_identical(mime_types(x), "text/plain")
  expect_named(mime_bundle(x)$data, "text/plain")
  expect_named(mime_bundle(x, c("text/plain", "text/html"))$data, "text/plain")
})

test_that("tables are on when jupyter.display is attached", {
  local_tables(NA)
  local_mocked_bindings(is_attached = function() TRUE)

  expect_true(display_enabled("data.frame"))
})

test_that("tables are off when jupyter.display is only loaded", {
  local_tables(NA)
  local_mocked_bindings(is_attached = function() FALSE)

  expect_false(display_enabled("data.frame"))
})

test_that("a data frame is a table, and text as print() writes it", {
  local_tables()
  x <- data.frame(x = c(1.5, 22), y = c("a", NA))

  expect_identical(mime_types(x), c("text/plain", "text/html"))

  bundle <- mime_bundle(x)
  expect_identical(
    bundle$data[["text/plain"]],
    paste(capture.output(print(x)), collapse = "\n")
  )
  expect_snapshot(cat(bundle$data[["text/html"]]))
})

test_that("text/plain is hera's, the kernel's text, in a kernel", {
  local_tables()
  hera::local_mock_kernel()
  x <- data.frame(x = 1:2)

  expect_identical(
    mime_bundle(x)$data[["text/plain"]],
    paste(capture.output(print(x)), collapse = "\n")
  )
})

test_that("cells and names are escaped", {
  local_tables()
  x <- data.frame(`<b>` = "a & <i>", check.names = FALSE)

  html <- mime_bundle(x)$data[["text/html"]]
  expect_match(html, "&lt;b&gt;", fixed = TRUE)
  expect_match(html, "a &amp; &lt;i&gt;", fixed = TRUE)
  expect_no_match(html, "<i>", fixed = TRUE)
})

test_that("columns show their type", {
  local_tables()
  x <- data.frame(
    lgl = TRUE,
    int = 1L,
    dbl = 1.5,
    chr = "a",
    fct = factor("a"),
    ord = factor("a", ordered = TRUE),
    date = as.Date("2026-12-18"),
    dttm = as.POSIXct("2026-12-18 12:00:00", tz = "UTC"),
    cpl = 1i
  )
  x$list <- list(1:3)

  html <- mime_bundle(x)$data[["text/html"]]
  for (type in names(x)) {
    expect_match(html, sprintf("&lt;%s&gt;", type), fixed = TRUE)
  }
  expect_match(html, "<td>2026-12-18</td>", fixed = TRUE)
  expect_match(html, "<td>&lt;int [3]&gt;</td>", fixed = TRUE)
})

test_that("tibbles are tables without row names", {
  skip_if_not_installed("tibble")
  local_tables()
  x <- tibble::tibble(x = 1:2, y = c("a", "b"))

  html <- mime_bundle(x)$data[["text/html"]]
  expect_match(html, "<caption>A tibble: 2 \u00d7 2</caption>", fixed = TRUE)
  expect_no_match(html, 'scope="row"', fixed = TRUE)
})

test_that("large data frames show their first and last rows and columns", {
  local_tables()
  local_display_options(group = "tables", max_rows = 4, max_cols = 3)
  x <- as.data.frame(matrix(seq_len(100), nrow = 10))

  html <- mime_bundle(x)$data[["text/html"]]
  expect_snapshot(cat(html))
  expect_match(html, "A data frame: 10 \u00d7 10", fixed = TRUE)
})

test_that("empty data frames are tables", {
  local_tables()

  expect_match(
    mime_bundle(data.frame())$data[["text/html"]],
    "A data frame: 0 \u00d7 0",
    fixed = TRUE
  )
  expect_match(
    mime_bundle(data.frame(x = integer()))$data[["text/html"]],
    "A data frame: 0 \u00d7 1",
    fixed = TRUE
  )
})

test_that("display_options() splices options", {
  limits <- list(max_rows = 4, max_cols = NULL)
  local_display_options(group = "tables", !!!limits)

  expect_identical(display_options("matrix")$matrix$max_rows, 4L)
})

test_that("limits must be numbers, at least 1", {
  expect_error(
    display_options(group = "tables", max_rows = 0),
    "`max_rows`",
    fixed = TRUE
  )
  expect_error(display_options("matrix", max_cols = "a"), "`max_cols`")
  expect_error(display_options("matrix", max_rows = c(1, 2)), "`max_rows`")
})

test_that("a matrix has limits of its own", {
  local_tables()
  local_display_options("matrix", max_rows = 2)

  html <- mime_bundle(matrix(1:10, 5))$data[["text/html"]]
  expect_match(html, "\u22ee", fixed = TRUE)
  html <- mime_bundle(data.frame(x = 1:5))$data[["text/html"]]
  expect_no_match(html, "\u22ee", fixed = TRUE)
})

test_that("a matrix is a table, with its type in the caption", {
  local_tables()
  x <- matrix(c(1.5, 2, 3, 4), 2, dimnames = list(c("a", "b"), c("u", "v")))

  bundle <- mime_bundle(x)
  expect_identical(mime_types(x), c("text/plain", "text/html"))
  expect_identical(
    bundle$data[["text/plain"]],
    paste(capture.output(print(x)), collapse = "\n")
  )
  expect_snapshot(cat(bundle$data[["text/html"]]))
})

test_that("a matrix without dimnames has no header or row names", {
  local_tables()
  x <- matrix(c("a", NA, "c", "d"), 2)

  html <- mime_bundle(x)$data[["text/html"]]
  expect_match(html, "A matrix: 2 \u00d7 2 of type chr", fixed = TRUE)
  expect_no_match(html, "<thead>", fixed = TRUE)
  expect_no_match(html, "<th", fixed = TRUE)
  expect_match(html, "<td>NA</td>", fixed = TRUE)
})

test_that("matrices stay text unless tables are on", {
  local_tables(FALSE)

  expect_identical(mime_types(diag(2)), "text/plain")
})

test_that("tibbles are formatted with pillar, as they print", {
  skip_if_not_installed("tibble")
  local_tables()
  x <- tibble::tibble(
    a = c(1.23456, -22.5, NA),
    b = c("x", NA, "zz"),
    l = list(1:3, "a", NULL)
  )

  html <- mime_bundle(x)$data[["text/html"]]
  expect_snapshot(cat(html))
  expect_match(html, "<td>1.23</td>", fixed = TRUE)
  expect_match(html, "<td>&lt;NA&gt;</td>", fixed = TRUE)
  expect_no_match(html, "\033", fixed = TRUE)
})

test_that("tibbles have as many significant digits as pillar.sigfig says", {
  skip_if_not_installed("tibble")
  local_tables()
  withr::local_options(pillar.sigfig = 5)

  html <- mime_bundle(tibble::tibble(a = 1.23456789))$data[["text/html"]]
  expect_match(html, "<td>1.2346</td>", fixed = TRUE)
})

test_that("the caption of a tibble is its header, one line each", {
  skip_if_not_installed("tibble")
  local_tables()
  # A class with a header of its own, as grouped data has.
  registerS3method(
    "tbl_sum",
    "my_tbl",
    function(x) c("A tibble" = "1 \u00d7 1", "Groups" = "g [1]"),
    envir = asNamespace("pillar")
  )
  withr::defer(rm(
    list = "tbl_sum.my_tbl",
    envir = asNamespace("pillar")[[".__S3MethodsTable__."]]
  ))
  x <- structure(
    tibble::tibble(a = 1),
    class = c("my_tbl", "tbl_df", "tbl", "data.frame")
  )

  expect_match(
    mime_bundle(x)$data[["text/html"]],
    "<caption>A tibble: 1 \u00d7 1<br>Groups: g [1]</caption>",
    fixed = TRUE
  )
})

test_that("data frames are still formatted with format()", {
  local_tables()

  html <- mime_bundle(data.frame(a = 1.23456))$data[["text/html"]]
  expect_match(html, "<td>1.23456</td>", fixed = TRUE)
  expect_match(
    html,
    "<caption>A data frame: 1 \u00d7 1</caption>",
    fixed = TRUE
  )
})

test_that("nested columns of tibbles are formatted, as those of data frames", {
  skip_if_not_installed("tibble")
  local_display(TRUE, "data.frame")
  x <- tibble::tibble(
    d = tibble::tibble(a = 1:2, b = 3:4),
    m = matrix(5:8, 2)
  )
  html <- html_of(x)
  expect_match(html, "<td>1, 3</td><td>5, 7</td>", fixed = TRUE)
})

test_that("vectors made of lists show their values", {
  local_display(TRUE, "data.frame")
  x <- data.frame(x = 1:2)
  x$t <- as.POSIXlt(c("2020-01-01", "2021-02-03"), tz = "UTC")
  expect_match(html_of(x), "<td>2021-02-03</td>", fixed = TRUE)

  # Without a text for each element, their types show.
  registerS3method("format", "jd_list", function(x, ...) "one")
  x <- structure(list(1:2, "a"), class = "jd_list")
  expect_identical(format_column(x), c("<int [2]>", "a"))
})

test_that("text in another encoding is valid UTF-8", {
  local_display(TRUE)
  bad <- "\xe9abc"
  latin1 <- iconv("caf\u00e9", "UTF-8", "latin1")
  values <- list(
    data.frame(x = bad),
    data.frame(x = factor(bad)),
    stats::setNames(data.frame(1), bad),
    matrix(bad),
    htmltools::p(bad)
  )
  if (requireNamespace("tibble", quietly = TRUE)) {
    values <- c(values, list(tibble::tibble(x = bad)))
  }
  for (value in values) {
    html <- html_of(value)
    expect_true(validUTF8(html))
    expect_match(html, "abc")
  }
  expect_match(html_of(data.frame(x = latin1)), "caf\u00e9", fixed = TRUE)
  expect_match(html_of(matrix(bad)), "&lt;e9&gt;abc", fixed = TRUE)
})

test_that("without columns, there are no cells", {
  local_display(TRUE, group = "tables")
  html <- html_of(data.frame(row.names = 1:2))
  expect_no_match(html, "<td>", fixed = TRUE)
  expect_no_match(html, "<thead>", fixed = TRUE)
  expect_match(html, "2 \u00d7 0", fixed = TRUE)
  expect_no_match(html_of(matrix(0, 2, 0)), "<td>", fixed = TRUE)
})

test_that("matrices of lists summarise their elements", {
  local_display(TRUE, "matrix")
  html <- html_of(matrix(list(1, "a", NULL, mtcars), 2))
  expect_match(html, "<td>&lt;df [32 \u00d7 11]&gt;</td>", fixed = TRUE)
  expect_match(html, "<td>NULL</td>", fixed = TRUE)
})

test_that("anova tables and time series stay text, unless turned on", {
  local_display(TRUE, group = "tables")
  tab <- stats::anova(stats::lm(mpg ~ wt, mtcars))
  series <- stats::ts(matrix(1:6, 3), start = 2000)
  expect_identical(mime_types(tab), "text/plain")
  expect_identical(mime_types(series), "text/plain")

  local_display(TRUE, c("anova", "mts"))
  expect_match(html_of(tab), "<table", fixed = TRUE)
  expect_match(html_of(series), "<table", fixed = TRUE)
})
