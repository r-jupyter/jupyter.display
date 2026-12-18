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

# Sets options of representations while the calling test runs.
local_display_options <- function(..., .local_envir = parent.frame()) {
  old <- display_options(...)
  withr::defer(display_restore(old), envir = .local_envir)
}
