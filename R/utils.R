
check_is <- function(x, class, name = deparse(substitute(x)), error_call = caller_env() ) {
  if (!inherits(x, class)) {
    cli_abort("{.arg {name}} must be a {.cls {class}}", call = error_call)
  }
}

#' @importFrom tools file_ext
check_file_ext <- function(x, extension, name = deparse(substitute(x)), error_call = caller_env() ) {
  if (tools::file_ext(x) != extension) {
    cli_abort("{.arg {name}} must be a {.emph {extension}} file")
  }
}
