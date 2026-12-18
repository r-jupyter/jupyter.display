.onLoad <- function(libname, pkgname) {
  frontend_start()
}

.onUnload <- function(libpath) {
  frontend_stop()
}
