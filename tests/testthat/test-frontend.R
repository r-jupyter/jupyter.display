test_that("without a frontend that speaks the protocol, no comm opens", {
  kernel <- local_frontend(announce = FALSE)
  expect_length(kernel$comms("r-jupyter.display"), 0L)

  kernel$frontend_announce(list("r-jupyter.other" = list(protocols = list(1L))))
  expect_length(kernel$comms("r-jupyter.display"), 0L)
})

test_that("a frontend that announces the protocol gets a comm, each time", {
  kernel <- local_frontend(announce = FALSE)
  announce_display(kernel)
  expect_length(kernel$comms("r-jupyter.display"), 1L)

  announce_display(kernel, protocols = 2L)
  expect_length(kernel$comms("r-jupyter.display"), 1L)

  # Another page: a new comm, and the previous one closes.
  announce_display(kernel)
  comms <- kernel$comms("r-jupyter.display")
  expect_length(comms, 2L)
  expect_true(comms[[1]]$closed)
})

test_that("the comm opens with the catalogue", {
  kernel <- local_frontend()
  open <- display_sent(kernel)[[1]]
  expect_identical(open$version, 1L)
  expect_true(is_string(open$session))
  expect_identical(open$capabilities, list())
  expect_identical(
    vapply(open$classes, `[[`, "", "class"),
    represented_classes()
  )

  df <- catalogue_entry(open$classes, "data.frame")
  expect_identical(df$group, "tables")
  expect_true(df$opt_in)
  expect_false(df$customized)
  expect_identical(df$provider, "table")
  expect_identical(df$providers[[1]]$name, "table")
  expect_identical(df$providers[[1]]$package, "jupyter.display")
  expect_identical(df$providers[[1]]$mime_types, list("text/html"))
  expect_identical(
    df$options[[1]],
    list(
      name = "max_rows",
      description = "The most rows a table shows",
      type = "integer",
      minimum = 1L,
      default = 60L,
      value = 60L
    )
  )

  tag <- catalogue_entry(open$classes, "shiny.tag")
  expect_identical(tag$provider, "page")
  expect_identical(tag$options, list())
})

test_that("a change in code sends the state after the expression", {
  kernel <- local_frontend()
  frontend_callback()
  expect_length(display_sent(kernel), 1L)

  display_disable("matrix")
  display_options("data.frame", max_rows = 5)
  frontend_callback()
  sent <- display_sent(kernel)
  expect_length(sent, 2L)
  expect_identical(sent[[2]]$method, "state")
  matrix <- catalogue_entry(sent[[2]]$classes, "matrix")
  expect_false(matrix$enabled)
  expect_true(matrix$customized)
  df <- catalogue_entry(sent[[2]]$classes, "data.frame")
  expect_identical(df$options[[1]]$value, 5L)
})

test_that("subclasses with settings of their own are listed", {
  kernel <- local_frontend()
  display_disable("tbl_df")
  display_options("grouped_df", max_rows = 10)
  frontend_callback()
  classes <- display_sent(kernel)[[2]]$classes

  tbl <- catalogue_entry(classes, "tbl_df")
  expect_false(tbl$represented)
  expect_false(tbl$enabled)
  expect_identical(tbl$options, list())

  grouped <- catalogue_entry(classes, "grouped_df")
  expect_null(grouped$enabled)
  expect_identical(grouped$options[[1]]$name, "max_rows")
  expect_identical(grouped$options[[1]]$value, 10L)
})

test_that("a frontend changes settings, and gets an answer and the state", {
  kernel <- local_frontend()
  comm <- display_comm(kernel)
  kernel$frontend_send(
    comm,
    list(
      method = "set",
      request = "a1",
      settings = list(
        list(class = "matrix", enabled = FALSE),
        list(class = "data.frame", options = list(max_rows = 200)),
        list(group = "tags", enabled = FALSE),
        list(class = "tbl_df", enabled = TRUE)
      )
    )
  )
  expect_false(display_enabled("matrix"))
  expect_identical(display_option("data.frame", "max_rows"), 200L)
  expect_false(display_enabled("shiny.tag"))
  expect_true(the$enabled[["tbl_df"]])

  sent <- display_sent(kernel)
  expect_identical(
    sent[[2]],
    list(method = "set-result", request = "a1", status = "ok")
  )
  expect_identical(sent[[3]]$method, "state")
})

test_that("a setting that fails changes nothing, and the others apply", {
  kernel <- local_frontend()
  kernel$frontend_send(
    display_comm(kernel),
    list(
      method = "set",
      request = "a2",
      settings = list(
        list(
          class = "data.frame",
          enabled = FALSE,
          options = list(max_rows = 0)
        ),
        list(class = "matrix", provider = "reactable"),
        list(class = "matrix", enabled = FALSE),
        list(enabled = TRUE),
        list(class = "matrix", reset_options = list(1))
      )
    )
  )
  # The first fails on its option: its switch doesn't change.
  expect_false(has_settings("data.frame"))
  expect_false(display_enabled("matrix"))

  result <- display_sent(kernel)[[2]]
  expect_identical(result$status, "error")
  expect_identical(
    vapply(result$errors, `[[`, 0L, "index"),
    c(0L, 1L, 3L, 4L)
  )
  expect_match(result$errors[[1]]$message, "at least 1")
  expect_match(result$errors[[2]]$message, "no provider reactable")
  expect_match(result$errors[[3]]$message, "names a `class` or a `group`")
  expect_match(result$errors[[4]]$message, "array of strings")
})

test_that("reset drops a class's settings, and reset_options options", {
  kernel <- local_frontend()
  display_disable("data.frame")
  display_options("data.frame", max_rows = 5, max_cols = 3)
  kernel$frontend_send(
    display_comm(kernel),
    list(
      method = "set",
      settings = list(
        list(class = "data.frame", reset_options = list("max_cols")),
        list(class = "tbl_df", enabled = FALSE),
        list(class = "tbl_df", reset = TRUE)
      )
    )
  )
  expect_false(the$enabled[["data.frame"]])
  expect_identical(display_option("data.frame", "max_rows"), 5L)
  expect_identical(display_option("data.frame", "max_cols"), 20L)
  expect_false(has_settings("tbl_df"))

  state <- display_sent(kernel)[[3]]
  expect_false(any(vapply(state$classes, `[[`, "", "class") == "tbl_df"))

  kernel$frontend_send(
    display_comm(kernel),
    list(
      method = "set",
      settings = list(list(class = "data.frame", reset = TRUE))
    )
  )
  expect_false(has_settings("data.frame"))
})

test_that("messages R doesn't know are ignored", {
  kernel <- local_frontend()
  kernel$frontend_send(display_comm(kernel), list(method = "other"))
  kernel$frontend_send(display_comm(kernel), list(method = "set", settings = 1))
  sent <- display_sent(kernel)
  expect_length(sent, 3L)
  expect_identical(sent[[2]]$status, "error")
  expect_identical(sent[[3]]$method, "state")
})

test_that("outside a kernel, nothing starts", {
  expect_false(frontend_start())
})

test_that("settings read as a data frame are rows", {
  settings <- jsonlite::fromJSON(
    '[{"class": "matrix", "enabled": false},
      {"class": "data.frame", "options": {"max_rows": 200}},
      {"group": "tags", "reset_options": ["max_rows"]}]'
  )
  expect_s3_class(settings, "data.frame")
  expect_identical(
    rows_of(settings),
    list(
      list(class = "matrix", enabled = FALSE),
      list(class = "data.frame", options = list(max_rows = 200L)),
      list(group = "tags", reset_options = "max_rows")
    )
  )
})
