test_that("gt tables are an isolated page, and their cells as text", {
  skip_if_not_installed("gt")
  withr::local_options(viewer = function(...) stop("opened"))
  withr::local_options(browser = function(...) stop("opened"))
  tab <- gt::tab_header(gt::gt(data.frame(x = "a<b", y = 1.5)), "A title")

  expect_identical(mime_types(tab), c("text/plain", "text/html"))
  bundle <- mime_bundle(tab)
  expect_match(bundle$data[["text/html"]], "^<!doctype html>")
  expect_match(bundle$data[["text/html"]], "A title", fixed = TRUE)
  expect_match(bundle$data[["text/html"]], "a&lt;b", fixed = TRUE)
  expect_identical(bundle$metadata[["text/html"]], list(isolated = TRUE))
  expect_match(bundle$data[["text/plain"]], "1.5", fixed = TRUE)

  expect_named(mime_bundle(tab, "text/plain")$data, "text/plain")
  expect_named(mime_bundle(tab, "text/html")$data, "text/html")
})

test_that("groups of gt tables are all in one page", {
  skip_if_not_installed("gt")
  group <- gt::gt_group(
    gt::gt(data.frame(x = "first")),
    gt::gt(data.frame(x = "second"))
  )
  bundle <- mime_bundle(group)
  expect_match(bundle$data[["text/html"]], "first.*second")
  expect_identical(bundle$data[["text/plain"]], "A group of gt tables: 2")
})

test_that("browsable tags have a text, and don't open", {
  withr::local_options(viewer = function(...) stop("opened"))
  withr::local_options(browser = function(...) stop("opened"))
  tag <- htmltools::browsable(htmltools::p("a"))
  tags <- htmltools::browsable(htmltools::tagList(htmltools::p("a")))
  for (x in list(tag, tags)) {
    bundle <- mime_bundle(x)
    expect_identical(bundle$data[["text/plain"]], "<p>a</p>")
    expect_match(bundle$data[["text/html"]], "<p>a</p>", fixed = TRUE)
  }
})
