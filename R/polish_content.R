#' Wrapper for consistent behavior of polishers
#'
#' For internal use to mark all polish failures as "sparkle_polish_failure"
#' to allow for selectively failing when the polish fails
#'
#' @param x,`...` passed onto polish_contents
#' @keywords internal
#' @noRd
polish_content_wrapper <- function(x, ..., docx = NULL){
  tryCatch({
    polish_content(x, ... , docx = docx)
  }, error = function(e){
    class(e) <- c("polish_failure", class(e))
    cnd_signal(e)
  })
}
