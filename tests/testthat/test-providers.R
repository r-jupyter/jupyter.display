test_that("a provider is used once chosen, and the default stays until then", {
  local_providers()
  local_display(TRUE, "data.frame")
  df <- data.frame(x = 1)
  provide_named("data.frame", "words")

  expect_match(html_of(df), "<table", fixed = TRUE)

  old <- display_use("data.frame", "words")
  expect_identical(old, c(data.frame = NA_character_))
  expect_identical(html_of(df), "words")
  expect_identical(
    mime_bundle(df)$data[["text/plain"]],
    mime_bundle(df, "text/plain")$data[["text/plain"]]
  )

  older <- display_use("data.frame", "table")
  expect_identical(older, c(data.frame = "words"))
  expect_match(html_of(df), "<table", fixed = TRUE)
  display_restore(older)
  expect_identical(html_of(df), "words")
  display_restore(old)
  expect_match(html_of(df), "<table", fixed = TRUE)

  display_use("data.frame", "words")
  display_use("data.frame", NULL)
  expect_match(html_of(df), "<table", fixed = TRUE)
})

test_that("the switch turns off any provider", {
  local_providers()
  local_display(FALSE, "data.frame")
  provide_named("data.frame", "words")
  display_use("data.frame", "words")

  expect_identical(mime_types(data.frame(x = 1)), "text/plain")
  expect_null(html_of(data.frame(x = 1)))
})

test_that("display_methods() lists every provider, and the one in use", {
  local_providers()
  provide_named("data.frame", "words", package = "other")
  display_use("data.frame", "words")

  methods <- display_methods()
  df <- methods[methods$class == "data.frame", ]
  expect_identical(df$provider, c("table", "words"))
  expect_identical(df$package, c("jupyter.display", "other"))
  expect_identical(df$used, c(FALSE, TRUE))
  expect_identical(df$description[[2]], "The word words")
  expect_identical(df$topic, c("tables", NA))
  expect_true(methods$used[methods$class == "matrix"])
})

test_that("a provider gets the types asked for, among its own, and options", {
  local_providers()
  local_display(TRUE, "data.frame")
  local_display_options("data.frame", max_rows = 7)
  calls <- list()
  display_provide(
    "data.frame",
    name = "spy",
    description = "Keeps what it is called with",
    mime_types = c("text/html", "application/json"),
    mime_bundle = function(x, mimetypes, ..., options) {
      calls[[length(calls) + 1L]] <<- list(mimetypes, options)
      list(
        data = list(
          "text/plain" = "not used",
          "text/html" = "html",
          "application/json" = "{}"
        ),
        metadata = list("application/json" = list(expanded = TRUE))
      )
    }
  )
  display_use("data.frame", "spy")
  df <- data.frame(x = 1)

  expect_identical(
    mime_types(df),
    c("text/plain", "text/html", "application/json")
  )
  bundle <- mime_bundle(df)
  expect_named(bundle$data, mime_types(df))
  expect_no_match(bundle$data[["text/plain"]], "not used")
  expect_identical(
    bundle$metadata[["application/json"]],
    list(expanded = TRUE)
  )

  bundle <- mime_bundle(df, "application/json")
  expect_named(bundle$data, "application/json")
  mime_bundle(df, "text/plain")
  mime_bundle(df, "image/png")
  expect_length(calls, 2L)
  expect_identical(calls[[2]][[1]], "application/json")
  expect_identical(calls[[2]][[2]], list(max_rows = 7L, max_cols = 20L))
})

test_that("a subclass follows its class, unless it has a choice of its own", {
  local_providers()
  local_display(TRUE, "data.frame")
  df <- data.frame(x = 1)
  sub <- structure(df, class = c("jd_sub", "data.frame"))
  provide_named("data.frame", "words")

  display_use("jd_sub", "words")
  expect_identical(html_of(sub), "words")
  expect_match(html_of(df), "<table", fixed = TRUE)

  display_use("data.frame", "words")
  display_use("jd_sub", "table")
  expect_match(html_of(sub), "<table", fixed = TRUE)
  expect_identical(html_of(df), "words")
})

test_that("a provider for a subclass comes before those of its class", {
  local_providers()
  local_display(TRUE)
  df <- data.frame(x = 1)
  map <- structure(df, class = c("jd_map", "data.frame"))
  provide_named("jd_map", "map")
  provide_named("data.frame", "words")
  local_display(TRUE, "jd_map")

  expect_identical(html_of(map), "map")
  expect_match(html_of(df), "<table", fixed = TRUE)

  # The choice for the class is not one of the subclass.
  display_use("data.frame", "words")
  expect_identical(html_of(map), "map")

  # Those of the class can be chosen for the subclass, and text/plain is
  # there once.
  display_use("jd_map", "table")
  expect_match(html_of(map), "<table", fixed = TRUE)
  expect_named(
    mime_bundle(map)$data,
    c("text/plain", "text/html")
  )

  local_display(FALSE, "jd_map")
  expect_identical(mime_types(map), "text/plain")
  expect_null(html_of(map))
  expect_match(mime_bundle(map)$data[["text/plain"]], "x")
})

test_that("the class's own table isn't computed for a subclass's provider", {
  local_providers()
  local_display(TRUE)
  provide_named("jd_map", "map")
  local_display(TRUE, "jd_map")
  local_mocked_bindings(table_bundle = function(...) stop("computed"))
  map <- structure(data.frame(x = 1), class = c("jd_map", "data.frame"))
  expect_identical(html_of(map), "map")
})

test_that("a class of its own is represented, opt-in as data frames", {
  local_providers()
  x <- structure(list(), class = "jd_other")
  registerS3method("print", "jd_other", function(x, ...) cat("<other>\n"))
  expect_true(provide_named("jd_other", "words"))
  expect_true(provide_named("jd_other", "more"))

  local_mocked_bindings(is_attached = function() FALSE)
  expect_identical(mime_types(x), "text/plain")
  local_mocked_bindings(is_attached = function() TRUE)
  expect_identical(mime_types(x), c("text/plain", "text/html"))
  expect_identical(html_of(x), "words")
  expect_identical(mime_bundle(x)$data[["text/plain"]], "<other>")

  display_use("jd_other", "more")
  expect_identical(html_of(x), "more")

  methods <- display_methods()
  other <- methods[methods$class == "jd_other", ]
  expect_identical(other$group, c(NA_character_, NA_character_))
  expect_true(all(other$opt_in))
})

test_that("a class joins a group by a conversion", {
  local_providers()
  local_display(TRUE, group = "tables")
  display_provide(
    "jd_arrow",
    name = "table",
    description = "HTML table, like data frames",
    use = "table",
    as = function(x) data.frame(n = seq_len(x$n))
  )
  x <- structure(list(n = 5L), class = "jd_arrow")

  expect_identical(
    display_group("tables"),
    c("data.frame", "matrix", "jd_arrow")
  )
  local_display(TRUE, group = "tables")
  expect_match(html_of(x), "5 \u00d7 1", fixed = TRUE)
  expect_no_match(html_of(x), "\u22ee", fixed = TRUE)

  local_display_options("jd_arrow", max_rows = 2)
  expect_match(html_of(x), "\u22ee", fixed = TRUE)
  expect_identical(display_option("data.frame", "max_rows"), 60L)

  local_display(FALSE, group = "tables")
  expect_identical(mime_types(x), "text/plain")
})

test_that("a conversion must give what the representation takes", {
  local_providers()
  display_provide("jd_bad", "table", "Not a table", use = "table")
  local_display(TRUE, "jd_bad")
  expect_error(
    html_of(structure(list(), class = "jd_bad")),
    "from a data frame or a matrix, not from jd_bad"
  )
})

test_that("a class with methods of its own keeps them", {
  local_providers()
  registerS3method(
    "mime_bundle",
    "jd_owned",
    function(x, mimetypes, ...) list(data = list("text/html" = "own")),
    envir = asNamespace("hera")
  )
  expect_warning(
    result <- provide_named("jd_owned", "words"),
    "has its own mime_bundle() method",
    fixed = TRUE
  )
  expect_false(result)
  expect_identical(html_of(structure(1, class = "jd_owned")), "own")
  expect_false("jd_owned" %in% display_methods()$class)
})

test_that("names are unique for a class, but for the package that has it", {
  local_providers()
  provide_named("data.frame", "words", package = "one")
  expect_no_error(provide_named("data.frame", "words", package = "one"))
  expect_length(class_providers("data.frame"), 2L)

  expect_error(
    provide_named("data.frame", "words", package = "two"),
    "data.frame already has a provider words, from one."
  )
  expect_error(
    provide_named("data.frame", "table", package = "two"),
    "already has a provider table, from jupyter.display."
  )
  expect_no_error(provide_named("matrix", "words", package = "two"))
})

test_that("the package is the one that calls display_provide()", {
  local_providers()
  bundle <- function(x, mimetypes, ...) list(data = list())
  evalq(
    jupyter.display::display_provide("matrix", "a", "b", bundle),
    list2env(list(bundle = bundle), parent = asNamespace("stats"))
  )
  expect_identical(class_providers("matrix")$a$package, "stats")

  evalq(
    jupyter.display::display_provide("matrix", "c", "d", bundle),
    list2env(list(bundle = bundle), parent = globalenv())
  )
  expect_null(class_providers("matrix")$c$package)
  methods <- display_methods()
  expect_true(is.na(methods$package[methods$provider == "c"]))
})

test_that("display_provide() checks its arguments", {
  local_providers()
  bundle <- function(x, mimetypes, ...) list(data = list())
  expect_error(display_provide(1, "a", "b", bundle), "Classes must be strings")
  expect_error(display_provide("matrix", 1, "b", bundle), "`name`")
  expect_error(display_provide("matrix", "a", NA, bundle), "`description`")
  expect_error(display_provide("matrix", "a", "b"), "either `mime_bundle`")
  expect_error(
    display_provide("matrix", "a", "b", bundle, use = "table"),
    "either `mime_bundle`"
  )
  expect_error(
    display_provide("matrix", "a", "b", function(x) x),
    "a function of `x`, `mimetypes` and `...`",
    fixed = TRUE
  )
  expect_error(
    display_provide("matrix", "a", "b", bundle, mime_types = "text/plain"),
    "other than text/plain"
  )
  expect_error(
    display_provide("matrix", "a", "b", use = "tables"),
    '"table", "page"',
    fixed = TRUE
  )
  expect_identical(the$providers, list())
})

test_that("a provider that returns no data is an error", {
  local_providers()
  local_display(TRUE, "matrix")
  display_provide("matrix", "bad", "Bad", function(x, mimetypes, ...) "html")
  display_use("matrix", "bad")
  expect_error(html_of(diag(2)), "bad of matrix must return a list with `data`")
})

test_that("display_use() checks the provider", {
  local_providers()
  provide_named("jd_map", "map")
  expect_error(
    display_use("data.frame", "map"),
    "data.frame has no provider map. Its providers: table."
  )
  expect_error(display_use("tbl_df", "other"), "Its providers: ")
  expect_error(display_use("data.frame", 1), "`provider` must be a string")
  expect_error(display_use(NULL, "table"), "Classes must be strings")
  expect_identical(the$use, list())
})

test_that("frontends list the providers, and choose one", {
  kernel <- local_frontend()
  provide_named("data.frame", "words", package = "other")
  provide_named("jd_other", "session", package = NULL)
  frontend_callback()

  classes <- display_sent(kernel)[[2]]$classes
  df <- catalogue_entry(classes, "data.frame")
  expect_identical(df$provider, "table")
  expect_identical(
    df$providers[[2]],
    list(
      name = "words",
      package = "other",
      description = "The word words",
      mime_types = list("text/html")
    )
  )
  other <- catalogue_entry(classes, "jd_other")
  expect_false("group" %in% names(other))
  expect_false("package" %in% names(other$providers[[1]]))

  kernel$frontend_send(
    display_comm(kernel),
    list(
      method = "set",
      settings = list(
        list(class = "data.frame", provider = "words"),
        list(class = "tbl_df", provider = "table"),
        # Refused for its option: the provider doesn't change.
        list(
          class = "matrix",
          provider = "table",
          options = list(max_rows = 0)
        )
      )
    )
  )
  expect_identical(the$use, list(data.frame = "words", tbl_df = "table"))
  sent <- display_sent(kernel)
  expect_identical(sent[[3]]$errors[[1]]$index, 2L)
  classes <- sent[[4]]$classes
  expect_identical(catalogue_entry(classes, "data.frame")$provider, "words")
  expect_true(catalogue_entry(classes, "data.frame")$customized)
  expect_identical(catalogue_entry(classes, "tbl_df")$provider, "table")

  kernel$frontend_send(
    display_comm(kernel),
    list(
      method = "set",
      settings = list(list(class = "data.frame", reset = TRUE))
    )
  )
  expect_identical(the$use, list(tbl_df = "table"))
})
