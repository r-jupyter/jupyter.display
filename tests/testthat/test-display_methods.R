# A value of each class that jupyter.display represents.
examples <- function() {
  list(
    data.frame = data.frame(x = 1),
    matrix = diag(2),
    shiny.tag = htmltools::p("a"),
    shiny.tag.list = htmltools::tagList(htmltools::p("a")),
    gt_tbl = gt::gt(data.frame(x = 1)),
    gt_group = gt::gt_group(gt::gt(data.frame(x = 1)))
  )
}

local_all <- function(value, .local_envir = parent.frame()) {
  local_display(value, .local_envir = .local_envir)
}

test_that("the methods registered are those listed, for both generics", {
  skip_if_not_installed("gt")
  registered <- getNamespaceInfo("jupyter.display", "S3methods")
  listed <- display_methods()$class

  for (generic in c("mime_bundle", "mime_types")) {
    classes <- registered[registered[, 1] == generic, 2]
    expect_setequal(classes, listed)
  }
  expect_setequal(names(examples()), listed)
})

test_that("each class has the MIME types listed when on", {
  skip_if_not_installed("gt")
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
  skip_if_not_installed("gt")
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
  local_all(NA)
  methods <- display_methods()
  expect_identical(methods$class[methods$opt_in], c("data.frame", "matrix"))

  local_mocked_bindings(is_attached = function() FALSE)
  expect_identical(display_methods()$enabled, !methods$opt_in)

  local_mocked_bindings(is_attached = function() TRUE)
  expect_true(all(display_methods()$enabled))
})

test_that("the jupyter.display option is for all, unless turned on by class", {
  local_all(NA)
  withr::local_options(jupyter.display = FALSE)
  expect_false(any(display_methods()$enabled))
  expect_identical(mime_types(htmltools::p("a")), "text/plain")

  local_display(TRUE, "data.frame")
  methods <- display_methods()
  expect_identical(methods$class[methods$enabled], "data.frame")

  display_reset("data.frame")
  withr::local_options(jupyter.display = TRUE)
  local_mocked_bindings(is_attached = function() FALSE)
  expect_true(all(display_methods()$enabled))
})

test_that("each class is turned on or off on its own", {
  local_all(TRUE)
  local_display(FALSE, "matrix")

  expect_identical(mime_types(diag(2)), "text/plain")
  expect_identical(mime_types(data.frame(x = 1)), c("text/plain", "text/html"))
})

test_that("subclasses follow their class", {
  skip_if_not_installed("tibble")
  local_all(TRUE)
  local_display(FALSE, "data.frame")

  expect_identical(mime_types(tibble::tibble(x = 1)), "text/plain")
})

test_that("display_classes() splices classes", {
  classes <- list("matrix", c("table", "shiny.tag"))
  expect_identical(
    display_classes(!!!classes, "matrix"),
    c("matrix", "table", "shiny.tag")
  )
  expect_identical(display_classes(!!!list()), represented_classes())
})

test_that("display_enable() and display_disable() return what they replace", {
  local_all(NA)

  old <- display_disable("shiny.tag")
  expect_identical(old, c(shiny.tag = NA))
  expect_false(display_enabled("shiny.tag"))

  older <- display_enable("shiny.tag", "matrix")
  expect_identical(older, c(shiny.tag = FALSE, matrix = NA))

  display_restore(older)
  expect_false(display_enabled("shiny.tag"))
  display_restore(old)
  expect_identical(display_set("shiny.tag", NA), c(shiny.tag = NA))
})

test_that("display_group() gives the classes of a group", {
  expect_identical(display_group("tables"), c("data.frame", "matrix"))
  expect_identical(display_group("tags"), c("shiny.tag", "shiny.tag.list"))
  expect_setequal(unique(display_methods()$group), c("tables", "tags", "gt"))
  for (group in unique(display_methods()$group)) {
    methods <- display_methods()
    expect_identical(
      display_group(group),
      methods$class[methods$group == group]
    )
  }
  expect_error(display_group("table"), '"tables", "tags"', fixed = TRUE)
})

test_that("classes must be strings", {
  expect_error(display_disable(1), "Classes must be strings")
  expect_error(display_disable(NA_character_), "Classes must be strings")
  expect_error(display_restore(TRUE), "`old`", fixed = TRUE)
})

test_that("groups are turned on or off together, with classes", {
  local_all(TRUE)

  old <- display_disable(group = "tables")
  expect_named(old, c("data.frame", "matrix"))
  expect_false(display_enabled("data.frame"))
  expect_false(display_enabled("matrix"))
  expect_true(display_enabled("shiny.tag"))

  display_reset(group = "tables")
  older <- display_disable("shiny.tag", group = c("tables", "tags", "gt"))
  expect_named(
    older,
    c(
      "shiny.tag",
      "data.frame",
      "matrix",
      "shiny.tag.list",
      "gt_tbl",
      "gt_group"
    )
  )
  expect_false(any(display_methods()$enabled))
  display_restore(older)

  expect_error(display_disable(group = "table"), "`group`", fixed = TRUE)
})

test_that("display_options() gives the options, by class", {
  expect_identical(
    display_options(group = "tables"),
    list(
      data.frame = list(max_rows = 60L, max_cols = 20L),
      matrix = list(max_rows = 60L, max_cols = 20L)
    )
  )
  expect_identical(display_options("shiny.tag"), list(shiny.tag = list()))
  expect_identical(
    display_methods()$options,
    c(rep("max_rows, max_cols", 2), rep("", 4))
  )
})

test_that("display_options() sets options, and returns what they were", {
  old <- display_options(group = "tables", max_rows = 10)
  on.exit(display_restore(old))
  expect_identical(
    old,
    list(data.frame = list(max_rows = NULL), matrix = list(max_rows = NULL))
  )

  older <- display_options("matrix", max_rows = 5, max_cols = 3)
  expect_identical(display_options("data.frame")$data.frame$max_rows, 10L)
  expect_identical(
    display_options("matrix")$matrix,
    list(max_rows = 5L, max_cols = 3L)
  )

  display_restore(older)
  expect_identical(
    display_options("matrix")$matrix,
    list(max_rows = 10L, max_cols = 20L)
  )

  display_options("matrix", max_rows = NULL)
  expect_identical(display_options("matrix")$matrix$max_rows, 60L)
})

test_that("only the options of the classes can be set", {
  expect_error(
    display_options(group = "tags", max_rows = 10),
    "shiny.tag has no option max_rows. Its options: none."
  )
  expect_error(
    display_options("data.frame", rows = 10),
    "Its options: max_rows, max_cols."
  )
})

test_that("a subclass follows its class, unless turned on or off itself", {
  skip_if_not_installed("tibble")
  local_all(TRUE)
  tbl <- tibble::tibble(x = 1)

  expect_identical(mime_types(tbl), c("text/plain", "text/html"))

  local_display(FALSE, "tbl_df")
  expect_identical(mime_types(tbl), "text/plain")
  expect_identical(mime_types(data.frame(x = 1)), c("text/plain", "text/html"))

  # The most specific setting decides.
  local_display(FALSE, "data.frame")
  local_display(TRUE, "tbl_df")
  expect_identical(mime_types(tbl), c("text/plain", "text/html"))
  expect_identical(mime_types(data.frame(x = 1)), "text/plain")
})

test_that("a subclass has options of its own", {
  skip_if_not_installed("tibble")
  local_display(TRUE, group = "tables")
  local_display_options("tbl_df", max_rows = 2)

  expect_identical(
    display_options("tbl_df"),
    list(tbl_df = list(max_rows = 2L))
  )
  expect_match(
    mime_bundle(tibble::tibble(x = 1:5))$data[["text/html"]],
    "\u22ee",
    fixed = TRUE
  )
  expect_no_match(
    mime_bundle(data.frame(x = 1:5))$data[["text/html"]],
    "\u22ee",
    fixed = TRUE
  )
})

test_that("a subclass has the options of any group", {
  expect_error(
    display_options("tbl_df", rows = 10),
    "tbl_df has no option rows. Its options: max_rows, max_cols."
  )
  expect_length(display_options("tbl_df")$tbl_df, 0)
})
