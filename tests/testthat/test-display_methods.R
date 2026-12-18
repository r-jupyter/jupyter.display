# A value of each class that jupyter.display represents.
examples <- function() {
  list(
    data.frame = data.frame(x = 1),
    matrix = diag(2),
    shiny.tag = htmltools::p("a"),
    shiny.tag.list = htmltools::tagList(htmltools::p("a"))
  )
}

local_all <- function(value, .local_envir = parent.frame()) {
  options <- display_methods()$option
  withr::local_options(
    stats::setNames(rep(list(value), length(options)), options),
    .local_envir = .local_envir
  )
}

test_that("the methods registered are those listed, for both generics", {
  registered <- getNamespaceInfo("jupyter.display", "S3methods")
  listed <- display_methods()$class

  for (generic in c("mime_bundle", "mime_types")) {
    classes <- registered[registered[, 1] == generic, 2]
    expect_setequal(classes, listed)
  }
  expect_setequal(names(examples()), listed)
})

test_that("each class has the MIME types listed when on", {
  local_all(TRUE)
  methods <- display_methods()
  expect_true(all(methods$enabled))

  for (i in seq_len(nrow(methods))) {
    types <- strsplit(methods$mime_types[[i]], ", ", fixed = TRUE)[[1]]
    value <- examples()[[methods$class[[i]]]]
    expect_identical(mime_types(value), types)
    expect_named(mime_bundle(value)$data, types, ignore.order = TRUE)
  }
})

test_that("each class is text only when off", {
  local_all(FALSE)
  methods <- display_methods()
  expect_false(any(methods$enabled))

  for (class in methods$class) {
    value <- examples()[[class]]
    expect_identical(mime_types(value), "text/plain")
    expect_named(
      mime_bundle(value, c("text/plain", "text/html"))$data,
      "text/plain"
    )
  }
})

test_that("without options, opt-in ones are on only while attached", {
  local_all(NULL)
  methods <- display_methods()
  expect_identical(methods$class[methods$opt_in], c("data.frame", "matrix"))

  local_mocked_bindings(is_attached = function() FALSE)
  expect_identical(display_methods()$enabled, !methods$opt_in)

  local_mocked_bindings(is_attached = function() TRUE)
  expect_true(all(display_methods()$enabled))
})

test_that("the jupyter.display option is for all, unless their own is set", {
  local_all(NULL)
  withr::local_options(jupyter.display = FALSE)
  expect_false(any(display_methods()$enabled))
  expect_identical(mime_types(htmltools::p("a")), "text/plain")

  withr::local_options(jupyter.display.tables = TRUE)
  methods <- display_methods()
  expect_identical(methods$class[methods$enabled], c("data.frame", "matrix"))

  withr::local_options(jupyter.display = TRUE, jupyter.display.tables = NULL)
  local_mocked_bindings(is_attached = function() FALSE)
  expect_true(all(display_methods()$enabled))
})
