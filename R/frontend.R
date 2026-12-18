# The session comm of the display protocol (PROTOCOL.md of
# jupyterlab-r-display): R sends the catalogue of the classes it represents,
# with their settings, and frontends change the settings.
#
# The extension is optional: the comm opens only for frontends that announce
# the protocol, and nothing else depends on it. There is one comm per
# kernel, opened again for frontends that connect later: frontends use the
# newest.

display_target <- "r-jupyter.display"
display_protocol_version <- 1L

frontend <- new.env(parent = emptyenv())

# Starts the protocol: opens the comm if a frontend speaks it already, and
# when one announces it. Sends the catalogue again after each top-level
# expression that changed it. Outside a kernel with comms, does nothing.
frontend_start <- function() {
  frontend_stop()
  if (!hera::xeusr_has_capability("comm")) {
    return(invisible(FALSE))
  }
  frontend$session <- new_session_id()
  frontend$stop_announce <- hera::frontend_on_announce(frontend_announced)
  frontend$callback <- addTaskCallback(
    frontend_callback,
    name = display_target
  )
  if (frontend_speaks()) {
    frontend_open()
  }
  invisible(TRUE)
}

frontend_stop <- function() {
  if (!is.null(frontend$callback)) {
    removeTaskCallback(display_target)
    frontend$callback <- NULL
  }
  if (!is.null(frontend$stop_announce)) {
    frontend$stop_announce()
    frontend$stop_announce <- NULL
  }
  frontend_close()
  invisible()
}

# Whether a frontend announced the protocol, with a version R speaks.
frontend_speaks <- function() {
  tryCatch(
    hera::frontend_has(display_target, protocol = display_protocol_version),
    error = function(cnd) FALSE
  )
}

# Identifies the kernel's process, in the catalogue and in outputs. Not from
# R's random numbers, which would change the user's.
new_session_id <- function() {
  sprintf(
    "%x%x",
    Sys.getpid(),
    as.integer((as.numeric(Sys.time()) * 1000) %% .Machine$integer.max)
  )
}

# Opens a new comm with the catalogue, and closes the previous one.
frontend_open <- function() {
  previous <- frontend$comm
  frontend$classes <- catalogue_classes()

  comm <- hera::comm_new(display_target, description = "display")
  comm$on_message(frontend_on_message)
  comm$open(
    data = list(
      version = display_protocol_version,
      session = frontend$session,
      capabilities = list(),
      classes = frontend$classes
    )
  )
  frontend$comm <- comm

  if (!is.null(previous)) {
    previous$close()
  }
  invisible(comm)
}

frontend_close <- function() {
  if (!is.null(frontend$comm)) {
    frontend$comm$close()
    frontend$comm <- NULL
  }
  invisible()
}

# Sends the catalogue when it changed, or always with `force`.
frontend_refresh <- function(force = FALSE) {
  if (is.null(frontend$comm)) {
    return(invisible(FALSE))
  }
  classes <- catalogue_classes()
  if (!force && identical(classes, frontend$classes)) {
    return(invisible(FALSE))
  }
  frontend$classes <- classes
  frontend_send(list(method = "state", classes = classes))
  invisible(TRUE)
}

# A frontend that closed the comm, as one without the extension does,
# doesn't stop R from sending to the others.
frontend_send <- function(data) {
  if (is.null(frontend$comm)) {
    return(invisible())
  }
  tryCatch(
    frontend$comm$send(data = data),
    xeusr_comm_closed = function(cnd) NULL
  )
  invisible()
}

# The task callback: TRUE keeps it. It never fails, so that it never stops
# the user's code or removes itself.
frontend_callback <- function(expr, value, ok, visible) {
  tryCatch(frontend_refresh(), error = function(cnd) NULL)
  TRUE
}

# Called with what a frontend announces, each time it does.
frontend_announced <- function(capabilities, connection) {
  capability <- capabilities[[display_target]]
  if (display_protocol_version %in% unlist(capability$protocols)) {
    frontend_open()
  }
  invisible()
}

# Messages from frontends, handled between cells.
frontend_on_message <- function(message) {
  data <- message$content$data
  if (identical(data$method, "set")) {
    tryCatch(frontend_set(data$settings, data$request), error = function(cnd) {
      NULL
    })
  }
  invisible()
}

# Applies settings from a frontend, in order, as the display_*() functions
# would, answers, and sends the catalogue. A setting that fails changes
# nothing; the others apply.
frontend_set <- function(settings, request = NULL) {
  errors <- list()
  if (is.data.frame(settings)) {
    settings <- rows_of(settings)
  }
  if (!is.list(settings)) {
    errors <- list(list(index = 0L, message = "`settings` must be a list."))
    settings <- list()
  }
  for (i in seq_along(settings)) {
    enabled <- the$enabled
    options <- the$options
    error <- tryCatch(
      {
        apply_setting(settings[[i]])
        NULL
      },
      error = function(cnd) conditionMessage(cnd)
    )
    if (!is.null(error)) {
      the$enabled <- enabled
      the$options <- options
      errors[[length(errors) + 1L]] <- list(index = i - 1L, message = error)
    }
  }
  result <- list(
    method = "set-result",
    request = request,
    status = if (length(errors)) "error" else "ok"
  )
  if (length(errors)) {
    result$errors <- errors
  }
  frontend_send(result)
  frontend_refresh(force = TRUE)
  invisible(result)
}

# One setting (PROTOCOL.md, "Changing settings").
apply_setting <- function(setting) {
  if (!is.list(setting) || is.null(names(setting))) {
    stop("A setting must be an object.", call. = FALSE)
  }
  classes <- if (!is.null(setting$class)) {
    if (!is_string(setting$class)) {
      stop("`class` must be a string.", call. = FALSE)
    }
    setting$class
  } else if (!is.null(setting$group)) {
    if (!is_string(setting$group)) {
      stop("`group` must be a string.", call. = FALSE)
    }
    display_group(setting$group)
  } else {
    stop("A setting names a `class` or a `group`.", call. = FALSE)
  }

  enabled <- setting$enabled
  if (!is.null(enabled) && !(isTRUE(enabled) || isFALSE(enabled))) {
    stop("`enabled` must be true or false.", call. = FALSE)
  }
  if (!is.null(setting$provider)) {
    check_provider(classes, setting$provider)
  }
  options <- setting$options
  if (!is.null(options) && (!is.list(options) || is.null(names(options)))) {
    stop("`options` must be an object.", call. = FALSE)
  }
  defaults <- unlist(setting$reset_options)
  if (!is.null(defaults) && !is.character(defaults)) {
    stop("`reset_options` must be an array of strings.", call. = FALSE)
  }
  if (length(defaults)) {
    options[defaults] <- list(NULL)
  }

  if (isTRUE(setting$reset)) {
    display_set(classes, NA)
    for (class in classes) {
      the$options[[class]] <- NULL
    }
  }
  if (!is.null(enabled)) {
    display_set(classes, enabled)
  }
  if (length(options)) {
    do.call(display_options, c(as.list(classes), options))
  }
  invisible()
}

# Each class has one provider for now, which can only be chosen again.
check_provider <- function(classes, provider) {
  if (!is_string(provider)) {
    stop("`provider` must be a string.", call. = FALSE)
  }
  for (class in classes) {
    providers <- if (class %in% represented_classes()) {
      representations[[class_group(class)]]$provider
    } else {
      vapply(representations, `[[`, "", "provider", USE.NAMES = FALSE)
    }
    if (!provider %in% providers) {
      stop(
        sprintf(
          "%s has no provider %s. Its providers: %s.",
          class,
          provider,
          paste(providers, collapse = ", ")
        ),
        call. = FALSE
      )
    }
  }
}

# The rows of a data frame, as lists without their missing fields: the kernel
# reads arrays of objects with jsonlite's simplification, which makes them
# data frames, and absent fields NA. Columns that are data frames, from
# objects, are rows too.
rows_of <- function(df) {
  lapply(seq_len(nrow(df)), function(i) {
    row <- lapply(df, function(column) {
      value <- if (is.data.frame(column)) {
        rows_of(column)[[i]]
      } else {
        column[[i]]
      }
      if (length(value) == 0L || (is.atomic(value) && all(is.na(value)))) {
        NULL
      } else {
        value
      }
    })
    Filter(Negate(is.null), row)
  })
}

is_string <- function(x) is.character(x) && length(x) == 1L && !is.na(x)

# The catalogue (PROTOCOL.md, "Opening the session comm"): the classes
# represented, then the subclasses with settings of their own. Vectors that
# are JSON arrays are lists, so that one element stays an array.
catalogue_classes <- function() {
  represented <- lapply(represented_classes(), catalogue_class)
  subclasses <- setdiff(
    c(
      names(Filter(Negate(is.na), the$enabled)),
      names(Filter(length, the$options))
    ),
    represented_classes()
  )
  c(represented, lapply(sort(unique(subclasses)), catalogue_subclass))
}

catalogue_class <- function(class) {
  group <- class_group(class)
  representation <- representations[[group]]
  options <- representation$options %||% list()
  list(
    class = class,
    represented = TRUE,
    group = group,
    opt_in = representation$opt_in,
    enabled = display_enabled(class),
    customized = has_settings(class),
    provider = representation$provider,
    providers = list(list(
      name = representation$provider,
      package = "jupyter.display",
      description = representation$approach,
      mime_types = as.list(setdiff(representation$mime_types, "text/plain"))
    )),
    options = unname(lapply(names(options), function(name) {
      catalogue_option(name, options[[name]], display_option(class, name))
    }))
  )
}

catalogue_subclass <- function(class) {
  enabled <- the$enabled[[class]] %||% NA
  set <- Filter(Negate(is.null), the$options[[class]] %||% list())
  known <- class_options(class)
  out <- list(class = class, represented = FALSE, customized = TRUE)
  if (!is.na(enabled)) {
    out$enabled <- enabled
  }
  out$options <- unname(lapply(names(set), function(name) {
    catalogue_option(name, known[[name]], set[[name]])
  }))
  out
}

catalogue_option <- function(name, option, value) {
  out <- list(
    name = name,
    description = option$description,
    type = option$type,
    minimum = option$minimum,
    maximum = option$maximum,
    default = option$default,
    value = value
  )
  Filter(Negate(is.null), out)
}

# Whether a class has settings of its own.
has_settings <- function(class) {
  !is.na(the$enabled[[class]] %||% NA) ||
    length(Filter(Negate(is.null), the$options[[class]] %||% list())) > 0L
}
