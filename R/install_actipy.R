#' Check the `actipy` Python Module
#'
#' @return A logical value indicating whether the `actipy` Python module is
#' available.
#' @export
#' @rdname actipy_setup
#' @examples
#' \donttest{
#' if (have_actipy()) {
#'   actipy_version()
#' }
#' }
have_actipy = function() {
  reticulate::py_module_available("actipy")
}

#' @export
#' @rdname actipy_setup
actipy_check = function() {
  step_version = try({
    actipy_version()
  }, silent = TRUE)
  have_actipy() && !inherits(step_version, "try-error") &&
    length(step_version) > 0
}

module_version = function(module = "numpy") {
  assertthat::is.scalar(module)
  if (!reticulate::py_module_available(module)) {
    stop(paste0(module, " is not installed!"))
  }
  df = reticulate::py_list_packages()
  df$version[df$package == module]
}

#' @export
#' @rdname actipy_setup
actipy_version = function() {
  module_version("actipy")
}
