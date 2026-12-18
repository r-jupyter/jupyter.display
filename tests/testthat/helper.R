# Turns the representations of classes and groups on (TRUE), off (FALSE) or
# back to their default (NA) while the calling test runs. Neither is all.
local_display <- function(
  value,
  classes = NULL,
  group = NULL,
  .local_envir = parent.frame()
) {
  set <- if (is.na(value)) {
    display_reset
  } else if (value) {
    display_enable
  } else {
    display_disable
  }
  old <- set(classes, group = group)
  withr::defer(display_restore(old), envir = .local_envir)
}

local_limits <- function(rows, cols, .local_envir = parent.frame()) {
  old <- display_table_limits(rows, cols)
  withr::defer(
    display_table_limits(old$rows, old$cols),
    envir = .local_envir
  )
}
