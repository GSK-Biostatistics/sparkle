#' convert flextable into ooxml for sparkle
#' Code simplified/copied from flextable::body_add_flextable
#'
#' @param x flextable
#' @param align alignment of table and caption
#' @param split should table be allowed to split
#' @param topcaption should caption be above or below the table
#' @param keepnext should content be marked for keep next.
#'
#' @importFrom rlang is_installed
#' @importFrom officer to_wml
#'
#' @noRd
#' @keywords internal
flextable_to_ooxml <- function(x, align = NULL, split = NULL,
                               topcaption = TRUE, keepnext = NULL){

  stopifnot(is_installed("flextable"))
  check_is(x, "flextable")

  if (!is.null(align)) {
    x$properties$align <- align
  }
  if (!is.null(split)) {
    x$properties$opts_word$split <- split
  }
  if (!is.null(keepnext)) {
    x$properties$opts_word$keep_with_next <- keepnext
  }

  caption_xml <- NULL
  if (!is.null(x[["caption"]][["value"]])) {
    caption_xml <- flextable_caption_default_docx_openxml(
      x = x,
      keep_with_next = topcaption,
      allow_autonum = TRUE
    )
  }

  tbl_xml <- to_wml(x, add_ns = TRUE)

  paste0(
    if(topcaption & !is.null(caption_xml)){caption_xml},
    tbl_xml,
    if(!topcaption & !is.null(caption_xml)){caption_xml}
  )
}

## copied from flextable:::caption_default_docx_openxml
## not for export
#' @importFrom utils getFromNamespace
#' @noRd
flextable_caption_default_docx_openxml <- function (x, keep_with_next = FALSE, allow_autonum = TRUE){
  func <- getFromNamespace("caption_default_docx_openxml", ns = "flextable")
  func(x, keep_with_next = keep_with_next, allow_autonum = allow_autonum)
}





