# Extracted from test-tables.R:280

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "jupyter.display", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
local_tables <- function(on = TRUE, .local_envir = parent.frame()) {
  local_display(on, group = "tables", .local_envir = .local_envir)
}

# test -------------------------------------------------------------------------
local_display(TRUE)
bad <- "\xe9abc"
latin1 <- iconv("caf\u00e9", "UTF-8", "latin1")
values <- list(
  data.frame(x = bad),
  data.frame(x = factor(bad)),
  stats::setNames(data.frame(1), bad),
  data.frame(x = I(list(bad))),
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
