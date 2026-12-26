# Extracted from test-tables.R:248

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "jupyter.display", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
local_tables <- function(on = TRUE, .local_envir = parent.frame()) {
  local_display(on, group = "tables", .local_envir = .local_envir)
}

# test -------------------------------------------------------------------------
skip_if_not_installed("tibble")
local_display(TRUE, "data.frame")
x <- tibble::tibble(
  d = tibble::tibble(a = 1:2, b = 3:4),
  m = matrix(5:8, 2)
)
html <- html_of(x)
