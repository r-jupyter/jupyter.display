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

# A mock kernel, with the display protocol started, and settings restored
# after the calling test. With `announce`, a frontend announced the protocol
# first.
local_frontend <- function(announce = TRUE, .local_envir = parent.frame()) {
  enabled <- the$enabled
  options <- the$options
  local_providers(.local_envir = .local_envir)
  withr::defer(
    {
      the$enabled <- enabled
      the$options <- options
    },
    envir = .local_envir
  )
  kernel <- hera::local_mock_kernel(.local_envir = .local_envir)
  if (announce) {
    announce_display(kernel)
  }
  frontend_start()
  withr::defer(frontend_stop(), envir = .local_envir)
  kernel
}

announce_display <- function(kernel, protocols = 1L) {
  kernel$frontend_announce(list(
    "r-jupyter.display" = list(protocols = as.list(protocols))
  ))
}

# The latest comm of the protocol, and what R sent on it.
display_comm <- function(kernel) {
  comms <- kernel$comms("r-jupyter.display")
  comms[[length(comms)]]
}

display_sent <- function(kernel) {
  lapply(kernel$sent(display_comm(kernel)), `[[`, "data")
}

catalogue_entry <- function(classes, class) {
  Filter(function(entry) identical(entry$class, class), classes)[[1]]
}

# Provided representations and the choices among them are restored after the
# calling test. Methods registered for new classes stay, and do nothing
# without providers.
local_providers <- function(.local_envir = parent.frame()) {
  providers <- the$providers
  use <- the$use
  withr::defer(
    {
      the$providers <- providers
      the$use <- use
    },
    envir = .local_envir
  )
}

# Provides a representation whose HTML is its name.
provide_named <- function(class, name, ...) {
  display_provide(
    class,
    name = name,
    description = paste("The word", name),
    mime_bundle = function(x, mimetypes, ...) {
      list(data = list("text/html" = name))
    },
    ...
  )
}

html_of <- function(x) {
  mime_bundle(x, c("text/plain", "text/html"))$data[["text/html"]]
}
