.onLoad <- function(libname, pkgname) {
  reticulate::py_require("actipy", python_version = "3.10")
}
