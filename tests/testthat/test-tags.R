test_that("htmltools tags are a standalone, isolated HTML page", {
  tag <- htmltools::tagList(htmltools::h1("hi"))

  expect_identical(mime_types(tag), c("text/plain", "text/html"))

  bundle <- mime_bundle(tag)
  expect_identical(bundle$data[["text/plain"]], "<h1>hi</h1>")
  expect_match(bundle$data[["text/html"]], "^<!doctype html>")
  expect_match(bundle$data[["text/html"]], "<h1>hi</h1>", fixed = TRUE)
  expect_identical(bundle$metadata[["text/html"]], list(isolated = TRUE))
})

test_that("a single tag is a page too", {
  bundle <- mime_bundle(htmltools::p("a"))

  expect_identical(bundle$data[["text/plain"]], "<p>a</p>")
  expect_match(bundle$data[["text/html"]], "<p>a</p>", fixed = TRUE)
})

test_that("only the MIME types asked for are computed", {
  bundle <- mime_bundle(htmltools::p("a"), "text/plain")

  expect_named(bundle$data, "text/plain")
  expect_identical(bundle$metadata, setNames(list(), character()))
})

test_that("text/plain is hera's, the kernel's text, in a kernel", {
  hera::local_mock_kernel()

  bundle <- mime_bundle(htmltools::p("a"))
  expect_identical(bundle$data[["text/plain"]], "<p>a</p>")
  expect_match(bundle$data[["text/html"]], "<p>a</p>", fixed = TRUE)
})

test_that("HTML dependencies are inlined, or linked when served", {
  dir <- withr::local_tempdir()
  # Exact bytes: writeLines() would write CRLF line endings on Windows.
  writeBin(charToRaw("var x = 1;\n"), file.path(dir, "x.js"))
  writeBin(charToRaw("h1 {}\n"), file.path(dir, "y.css"))
  local_dep <- htmltools::htmlDependency(
    "local",
    "1",
    src = c(file = dir),
    script = "x.js",
    stylesheet = "y.css"
  )
  served_dep <- htmltools::htmlDependency(
    "served",
    "1",
    src = c(href = "https://example.org/served"),
    script = list(list(src = "s.js", type = "module"))
  )
  tag <- htmltools::attachDependencies(
    htmltools::p("a"),
    list(local_dep, served_dep)
  )

  html <- mime_bundle(tag)$data[["text/html"]]

  js <- base64enc::base64encode(charToRaw("var x = 1;\n"))
  css <- base64enc::base64encode(charToRaw("h1 {}\n"))
  expect_match(
    html,
    paste0("data:application/javascript;base64,", js),
    fixed = TRUE
  )
  expect_match(html, paste0("data:text/css;base64,", css), fixed = TRUE)
  expect_match(
    html,
    '<script src="https://example.org/served/s.js" type="module">',
    fixed = TRUE
  )
})

test_that("tags are their HTML source only when turned off", {
  withr::local_options(jupyter.display.tags = FALSE)
  tag <- htmltools::p("a")

  expect_identical(mime_types(tag), "text/plain")
  expect_identical(mime_types(htmltools::tagList(tag)), "text/plain")
  bundle <- mime_bundle(tag, c("text/plain", "text/html"))
  expect_named(bundle$data, "text/plain")
  expect_identical(bundle$data[["text/plain"]], "<p>a</p>")
})
