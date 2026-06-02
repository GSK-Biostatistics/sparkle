#' Read a docx file
#'
#' Load in the docx file and associated metadata. Returns
#'
#' @param path path to a `.docx` file to add sparkle to
#' @param warn warn if the document does not have comments
#'
#' @returns a new `docx_container`
#' @importFrom officer read_docx
#'
#' @rdname docx_container
#' @export
load_docx <- function(path = NULL, warn = TRUE){
  docx_obj <- read_docx(path = path)
  comments_list <- read_comments(docx_obj, warn = warn)
  structure(
    list(
      rdocx = docx_obj,
      comments = comments_list$comment_df,
      comment_xml = comments_list$comment_xml
    ),
    class = "docx_container"
  )
}

#' @rdname docx_container
#' @export
reload_docx <- function(docx, warn = TRUE) {
  temp_docx <- tempfile(fileext = ".docx")
  save_docx(docx = docx, path = temp_docx)
  load_docx(temp_docx, warn = warn)
}

#' Save docx container
#'
#' @param docx a `docx_container`
#' @param path output path of the `.docx` file to be saved
#' @param update_on_open logical; if `TRUE` (default) reference fields are set
#'   to update automatically on opening the 'Word' document.
#'
#' @returns Saves the docx to the path specified and returns the output `path`, invisibly.
#'
#' @importFrom xml2 write_xml
#' @importFrom officer unpack_folder pack_folder
#'
#' @rdname docx_container
#' @export
save_docx <- function(docx, path, update_on_open = TRUE){
  check_file_ext(path, "docx")

  ## write docx to file
  alt_officer_save_steps(docx$rdocx)

  temp_word_unzip <- docx$rdocx$package_dir

  if (length(docx$comment_xml) > 0){
    write_xml(x = docx$comment_xml, file = file.path(temp_word_unzip, "word", "comments.xml"))
  }

  check_content_types(temp_word_unzip)

  if(update_on_open){
    set_update_on_open(docx$rdocx)
  }

  pack_folder(temp_word_unzip, path)
  invisible(path)

}



#' Updates Document settings to try to update field values automatically
#'
#' @param doc an `rdocx` object
#'
#' @importFrom xml2 read_xml write_xml xml_add_child as_xml_document
#'
#' @keywords internal
#' @noRd
set_update_on_open <- function(doc){

  settings_file <- file.path(doc$package_dir, "word","settings.xml")
  settings_xml <- read_xml(settings_file)

  if(!any(settings_xml |> xml_children() |> xml_name() == "w:updateFields")){
    xml_add_child(
      settings_xml,
      suppressWarnings(as_xml_document("<w:updateFields w:val=\"true\"/>"))
    )
  }

  write_xml(settings_xml, settings_file)

}

#' @importFrom xml2 `xml_attr<-`
#' @importFrom purrr walk
#' @importFrom tools file_ext

check_content_types <- function(word_dir){

  ct_path <- file.path(word_dir,"[Content_Types].xml")

  content_types_xml <- read_xml(ct_path)

  content_types_xml |>
    xml_children() |>
    walk(function(x) {
      if (xml_name(x) == "Override") {
        file <- xml_attr(x, "PartName")
        if (identical(tolower(file_ext(file)), "rtf")) {
          xml_attr(x, "ContentType") <- "application/rtf"
        }
        if (identical(tolower(file_ext(file)), "html")) {
          xml_attr(x, "ContentType") <- "text/html"
        }
      }
    })

  write_xml(content_types_xml, ct_path)

}

#' @importFrom utils getFromNamespace
#' @importFrom xml2 xml_find_all xml_child xml_length xml_name xml_add_child as_xml_document write_xml
alt_officer_save_steps <- function(x){

  ## process sections
  body <- xml_find_all(x$doc_obj$get(), "w:body")[[1]]
  last_body_node <- xml_child(body, search = xml_length(body))

  ## add final section to body if it does not end with sectPr
  if (!xml_name(last_body_node) %in% "sectPr") {
    str <- paste0("<w:sectPr",
                  " xmlns:w=\"http://schemas.openxmlformats.org/wordprocessingml/2006/main\"",
                  " xmlns:wp=\"http://schemas.openxmlformats.org/drawingml/2006/wordprocessingDrawing\"",
                  " xmlns:r=\"http://schemas.openxmlformats.org/officeDocument/2006/relationships\"",
                  " xmlns:w14=\"http://schemas.microsoft.com/office/word/2010/wordml\">",
                  "<w:type w:val=\"continuous\"/></w:sectPr>")
    xml_add_child(body, as_xml_document(str))
  }

  current_doc_styles <- getFromNamespace("read_docx_styles", asNamespace("officer"))(x$package_dir)

  xml_str <- getFromNamespace("xml_document_to_chrs", asNamespace("officer"))(x$doc_obj$get())
  xml_str <- getFromNamespace("convert_custom_styles_in_wml", asNamespace("officer"))(xml_str, current_doc_styles)
  x <- guess_and_set_even_and_odd_headers(x, xml_str)
  x <- getFromNamespace("replace_xml_body_from_chr",asNamespace("officer"))(x, xml_str)

  getFromNamespace("process_links", asNamespace("officer"))(x$doc_obj, type = "wml")
  getFromNamespace("process_docx_poured", asNamespace("officer"))(doc_obj  =x$doc_obj, relationships = x$doc_obj$relationship(),
                      content_type = x$content_type, package_dir = x$package_dir)
  getFromNamespace("process_images", asNamespace("officer"))(x$doc_obj, x$doc_obj$relationship(), x$package_dir)

  ## Update Ids that are not numbered already to 99 (word handles this later)
  all_ids_needing_updating <- xml_find_all(x$doc_obj$get(), "//*[@id='']")
  xml_attr(all_ids_needing_updating, "id") <- 99

  ## Save document
  write_xml(x$doc_obj$get(), file = x$doc_obj$file_name())
  if (nrow(x$doc_obj$rel_df()) > 0) {
    x$doc_obj$relationship() -> rels
    rels$write(file.path(x$package_dir, "word","_rels", "document.xml.rels"))
  }

  x$content_type$save()
  x$footnotes$save()
  x$rel$write(file.path(x$package_dir, "_rels", ".rels"))

}
# taken from officer, removed in v0.5.4 https://github.com/davidgohel/officer/blob/0d2bc8afcba3259e77cbdf90dc320427209fa3ba/R/docx_section.R#L274
guess_and_set_even_and_odd_headers <- function(x, xml_str) {
  test_even <- any(grepl(
    "(headerReference|footerReference)([^>]+)(w:type=\"even\")",
    xml_str
  ))
  if (test_even) {
    x$settings$even_and_odd_headers <- TRUE
  } else {
    x$settings$even_and_odd_headers <- FALSE
  }
  x
}
