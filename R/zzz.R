#' @importFrom cli cli_abort cli_inform
#' @importFrom glue glue glue_collapse
#' @importFrom rlang caller_env current_env is_string list2 cnd_signal
#' @importFrom sparkle load_docx save_docx add_comment_to_docx_container
#' @importFrom polish polish_content polish_content_word as_xml_nodeset as_xml_node_word
#' @import xml2
NULL

# Ignore global var
utils::globalVariables(".data")

officer__read_docx_styles <- function(package_dir){}

.onLoad <- function(libname, pkgname) {
  officer__read_docx_styles <<- getFromNamespace("read_docx_styles", asNamespace("officer"))
}
