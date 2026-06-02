#' Load template document
#'
#' Load a template 'Word' document with as many Insert paragraphs as
#' there are strings in `comment`.
#'
#' @param comment character vector of comment texts; one Insert paragraph is
#'   created per element.
#' @param acronyms named character vector of acronyms. If provided, an
#'   abbreviations table is added at the beginning of the document.
#'
#' @returns a `docx_container` with the comments
#'
#' @export
load_template_docx <- function(comment, acronyms = NULL) {
  # read the template_document.docx file
  docx_file <- system.file("test_files", "template_document.docx", package = "sparkle")
  docx <- load_docx(docx_file)
  doc_xml <- docx$rdocx$doc_obj$get()
  doc_body <- xml_find_all(doc_xml, ".//w:body")

  # remove the existing comment node from the xml
  xml2::xml_remove(docx$comments$comment_node[[1]])

  for (i in seq_along(comment)) {
    com <- comment[i]

    comment_id <- if (i == 1) {
      docx$comments$comment_id[1]
    } else {
      new_comment_id(docx)
    }

    id <- add_comment_to_docx_container(
      docx = docx,
      text = com,
      author = "Author",
      initials = "N/A",
      comment_id =  comment_id
    )$id

    if (i > 1) {
      xml_add_child(doc_body, p_insert_comment_node(id = id), .where = length(xml_children(doc_body)) -2)
    }

  }

  docx$comments <- xml_comments_to_tibble(docx$comment_xml, warn = FALSE, docx = docx)

  add_acronyms(doc_body, acronyms = acronyms)

  reload_docx(docx, warn = FALSE)
}


add_acronyms <- function(body, acronyms) {
  if (is.null(acronyms)) {
    return()
  }

  abbreviation_text_xml  <- polish_content_word("ABBREVIATIONS")
  abbreviation_table_xml <- polish_content_word(data.frame(names(acronyms), unlist(acronyms)))

  xml_remove(xml_find_first(abbreviation_table_xml, "w:tr"))

  xml_add_child(body, abbreviation_text_xml[[1]] , .where = 0)
  xml_add_child(body, abbreviation_table_xml[[1]], .where = 1)
}

p_insert_comment_node <- function(id, text = "Insert") {
  as_xml_node_word('
  <w:p>
    <w:commentRangeStart w:id="{id}"/>
    <w:r>
      <w:t>{text}</w:t>
    </w:r>
    <w:commentRangeEnd w:id="{id}"/>
    <w:r>
      <w:commentReference w:id="{id}"/>
    </w:r>
  </w:p>
  ')
}


