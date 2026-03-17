#' Read and parse the comments xml
#'
#' read the comments.xml file as well as the comment text from the docxument and
#' combine together into a tibble
#'
#' @param docx an `rdocx` object
#' @param warn warn if the documents does not have comments
#'
#' @importFrom tibble tibble
#' @importFrom stringr str_extract str_remove regex str_subset
#' @importFrom xml2 read_xml xml_find_all xml_attr xml_text xml_find_first xml_new_document
#' @importFrom purrr map map_chr pmap pmap_chr pmap_lgl
#' @importFrom dplyr filter mutate select
#' @importFrom rlang warn
#'
#' @keywords internal
read_comments <- function(docx, warn = TRUE){

  comment_xml <- get_comment_xml(docx)
  comment_df  <- xml_comments_to_tibble(comment_xml, docx = docx, warn = warn)

  list(
    comment_df = comment_df,
    comment_xml = comment_xml
  )

}

xml_comments_to_tibble <- function(comments_xml, docx, warn = TRUE) {
  comments <- xml_find_all(comments_xml, ".//w:comment")
  if (length(comments) == 0){
    return(empty_comments_tbl(warn = warn))
  }

  # Get comment ids and their text from comments table
  comment_df  <- tibble(
      comment_id     = comments |> xml_attr("id"),
      comment_text   = comments |> xml_text() |> trimws(),
      comment_author = comments |> xml_attr("author"),
      comment_node   = map(comments, ~.x)
    ) |>
    mutate(
      docx_comment_content_node      = read_comments__extract_comment_nodeset(docx$doc_obj$get(), .data$comment_id),
      docx_previous_content_metadata = read_comments__extract_content_metadata(.data$comment_text, .data$comment_node),
      docx_node                      = read_comments__extract_docx_node(.data$comment_id, .data$docx_comment_content_node, .data$docx_previous_content_metadata),
      docx_text                      = read_comments__extract_docx_text(.data$docx_node, .data$docx_previous_content_metadata),
      comment_text                   = read_comments__extract_comment_text(.data$comment_text, .data$docx_previous_content_metadata),
      comment_inline                 = read_comments__extract_comment_inline(.data$docx_node, .data$docx_text, .data$docx_previous_content_metadata)
    ) |>
    select(
      "comment_id",
      "docx_text",
      "comment_text",
      "comment_author",
      "comment_node",
      "docx_node",
      "docx_comment_content_node",
      "comment_inline",
      "docx_previous_content_metadata"
    )
  comment_df
}



# find_comment_nodeset() --------------------------------------------------

#' given nodeset, find comment nodeset
#' @noRd
find_comment_nodeset <- function(ref_nodeset, id){

  xpath_range_end <- if (comment_end_in_body(ref_nodeset, id)){
    glue(".//w:commentRangeEnd[@w:id='{id}']/preceding-sibling::*")
  } else {
    glue(".//w:commentRangeEnd[@w:id='{id}']/parent::*/preceding-sibling::*")
  }
  xpath_range_end <- glue("{xpath_range_end}|.//w:commentReference[@w:id='{id}']/ancestor::w:p")
  xpath_range_begin <- glue(".//w:commentRangeStart[@w:id='{id}']/parent::*/preceding-sibling::*|.//w:commentRangeStart[@w:id='{id}']")

  to_range_end   <- xml_find_all(ref_nodeset, xpath = xpath_range_end)
  to_range_begin <- xml_find_all(ref_nodeset, xpath = xpath_range_begin)

  to_range_end[!to_range_end %in% to_range_begin]

}

comment_end_in_body <- function(nodeset, id) {
  xpath <- glue(".//w:commentRangeEnd[@w:id='{id}']/parent::*")
  name <- xml_name(xml_find_all(nodeset, xpath))
  identical(name, "body")
}

#' List the available comments in docx_container
#'
#' @param docx a `docx_container`
#'
#' @importFrom dplyr select
#'
#' @rdname comment_utils
#' @export
comments_df <- function(docx){
  check_is(docx, "docx_container")

  docx$comments |>
    select(
      "comment_id",
      "docx_text",
      "comment_text",
      "comment_author"
    )

}


#' Pull the Comment with the matching ID
#'
#' Given a comment id, get the comment from the docx_container
#'
#' @param docx a `docx_container`
#' @param id the id of the comment to pull from comment
#'
#' @rdname comment_utils
#' @export
get_comment_id <- function(docx, id){
  check_is(docx, "docx_container")

  comment <- docx$comments[docx$comments$comment_id == id, ]

  if(nrow(comment) == 0){
    cli_abort(c(
      "Comment id {.emph {id}} is not an existing comment id.",
      i = "Run {.fn sparkle::comments_df} on the docx_container to verify the comment id."
    ), class = "sparkle_invalid_comment_id")
  }

  structure(
    as.list(comment),
    class = "sparkle_comment"
  )

}

#' Construct a new sparkle comment
#'
#' manually construct a sparkle comment for use
#'
#' @param comment_id id number of the comment
#' @param docx_text text of the highlighted text that is commented in the docx
#' @param comment_text text of the comment itself
#' @param comment_author Name of the author of the comment
#' @param comment_node list containing the node of the comment from the docx
#' @param docx_node list containing the node that contains comment in the docx
#' @param docx_comment_content_node list containing the nodes that are contained within the comment in the docx
#' @param comment_inline indicator if the commented node is inline or in a new paragraph
#' @param docx_previous_content_metadata List containing metadata from a previously added sparkle
#'
#' @rdname comment_utils
#' @export
new_sparkle_comment <-
  function(comment_id = -99,
           docx_text = "",
           comment_text = "",
           comment_author = "",
           comment_node = list(as_xml_nodeset("")),
           docx_node = list(as_xml_nodeset("")),
           docx_comment_content_node = list(as_xml_nodeset("")),
           comment_inline = FALSE,
           docx_previous_content_metadata = list(previous_content = FALSE, docx_text = NULL, content_hash = NULL, is_inline = NULL)
           ){

  structure(
    .Data = list(
      docx_text = docx_text,
      comment_text = comment_text,
      comment_author = comment_author,
      comment_node = comment_node,
      docx_node = docx_node,
      docx_comment_content_node = docx_comment_content_node,
      comment_inline = comment_inline,
      docx_previous_content_metadata = docx_previous_content_metadata
    ),
    class = "sparkle_comment"
  )

}

#' Check that the node has a valid xpath & not been removed from the document
#'
#' When a node is removed from the document, the path becomes "/w:p" as
#' opposed to "/w:document/w:body/w:p[INDEX]"
#'
#' @param x an xml node
#'
#' @importFrom xml2 xml_path
#'
#' @keywords internal
check_valid_comment_p_node <- function(x){
  !identical(dirname(xml_path(x)), "/")
}

get_comment_xml <- function(docx) {
  comment_xml_file <- file.path(docx$package_dir, "word", "comments.xml")
  if (!file.exists(comment_xml_file)){
    comment_xml <- missing_comment_xml()
  } else {
    comment_xml <- read_xml(comment_xml_file)
  }
  comment_xml
}

empty_comments_tbl <- function(warn = TRUE) {

  if (isTRUE(warn)) {
    warn(
      "No comments are listed with the document.",
      class = "sparkle_no_comments_warning"
    )
  }

  tibble(
    comment_id = character(0),
    docx_text = character(0),
    comment_text = character(0),
    comment_author = character(0),
    comment_node = list(),
    docx_node = list(),
    docx_comment_content_node = list(),
    comment_inline = logical(0),
    docx_previous_content_metadata = list()
  )

}


#' Simulate a comment xml file
#'
#' @importFrom xml2 read_xml
#' @noRd
missing_comment_xml <- function(){
  xml_file <- system.file("xml", "comments_empty.xml", package = "sparkle")
  read_xml(xml_file)
}


# add_comment_to_docx_container() -----------------------------------------

#' Create new comment
#'
#'
#' Insert comment metadata into word doc comments xml
#'
#' @param docx docx container
#' @param text character: comment body text.
#' @param author Author name
#' @param initials Author Initials
#'
#' @return new comment id number
#'
#' @export
#' @keywords internal
add_comment_to_docx_container <- function(docx, text, author = "{sparkle}", initials = "{sparkle}", comment_id = new_comment_id(docx), escape = TRUE){
  # Construct XML for new comment
  comment_date_time <- format(Sys.time(), "%Y-%m-%dT%XZ")
  text_out <- escape_comment_text(text, escape = escape)
  meta <- glue('<w:comment w:id="{comment_id}" w:author="{author}" w:date="{comment_date_time}" w:initials="{initials}">{text_out}</w:comment>')
  new_comment_meta_xml <- suppressWarnings(as_xml_document(meta))

  # Insert comment XML at end of "comments.xml"
  xml_add_child(docx$comment_xml, new_comment_meta_xml, .where = "after")

  # update comments tibble from updated xml
  list(
    id = comment_id,
    node = new_comment_meta_xml
  )
}

escape_comment_text <- function(text, escape = TRUE) {
  comments <- text
  if (escape) {
    start <- '<w:p><w:pPr><w:pStyle w:val="CommentText"/></w:pPr><w:r>'

    # only add the extra markup to the first elemnt of text
    reference <- c(
      '<w:rPr><w:rStyle w:val="CommentReference"/></w:rPr> <w:annotationRef/></w:r><w:r>',
      rep("", length(text) - 1)
    )
    end   <- "</w:t></w:r></w:p>"
    comments <- paste0(start, reference, "<w:t>", text, end)
  }
  paste0(comments, collapse = "")
}


# new_comment_id() --------------------------------------------------------

#' @importFrom xml2 xml_children xml_attrs
#' @importFrom purrr map_int
new_comment_id <- function(docx){
  comments <- xml_children(docx$comment_xml)
  ids <- map_int(comments, get_id)
  max(c(0, ids), na.rm = TRUE) + 1
}

get_id <- function(comment) {
  comment_attrs <- xml_attrs(comment)
  id_attr_name <- intersect(c("id", "w:id") , names(comment_attrs))
  as.integer(comment_attrs[[id_attr_name]])
}

# read_comments() helper functions ----------------------------------------

read_comments__extract_comment_nodeset <- function(docx_xml, comment_id) {
  map(comment_id, function(id) {
    find_comment_nodeset(docx_xml, id = id)
  })
}

read_comments__extract_content_metadata <- function(comment_text, comment_node) {
  input <- list(comment_text, comment_node)
  pmap(input, function(text, node){
    if (grepl("sparkle metadata - DO NOT EDIT", text)){
      text <- xml_find_all(node, ".//w:p") |> xml_text()

      metadata <- lapply(c("docx_text","content_hash","is_inline"), function(ref){
        text |>
          str_subset(paste0("^",ref,"=")) |>
          str_remove("^.*?=")
      })
      names(metadata) <- c("docx_text","content_hash","is_inline")
      metadata[["previous_content"]] <- TRUE
    } else {
      metadata <- list(previous_content = FALSE, docx_text = NULL, content_hash = NULL, is_inline = NULL)
    }
    metadata
  })
}

read_comments__extract_docx_node <- function(comment_id, docx_comment_content_node, docx_previous_content_metadata) {
  input <- list(comment_id, docx_comment_content_node, docx_previous_content_metadata)
  pmap(input, function(id, node, metadata) {
    extract_needed <- !metadata[["previous_content"]] || identical("TRUE", metadata[["is_inline"]])
    if (extract_needed) {
      xpath <- glue("//w:commentRangeEnd[@w:id='{id}']/preceding-sibling::*[preceding-sibling::w:commentRangeStart[@w:id='{id}']]")
      node <- xml_find_all(node, xpath = xpath)
    }
    node
  })
}

read_comments__extract_docx_text <- function(docx_node, docx_previous_content_metadata) {
  input <- list(docx_node, docx_previous_content_metadata)
  pmap_chr(input, function(node, metadata){
    if (metadata[["previous_content"]]){
      metadata[["docx_text"]]
    } else {
      xml_trimmed_text(node)
    }
  })
}

read_comments__extract_comment_text <- function(comment_text, docx_previous_content_metadata) {
  input <- list(comment_text, docx_previous_content_metadata)
  pmap_chr(input, function(text, metadata){
    if (metadata[["previous_content"]]){
      text <- gsub("sparkle metadata.*$", "", text)
    }
    text
  })
}

read_comments__extract_comment_inline <- function(docx_node, docx_text, docx_previous_content_metadata) {
  input <- list(docx_node, docx_text, docx_previous_content_metadata)
  pmap_lgl(input, function(node, text, metadata){
    if (metadata[["previous_content"]]){
      identical("TRUE", metadata[["is_inline"]])
    } else {
      ## if the text of the parent is not the same os the comment node text,
      ## then this insert is inline, not as a new paragraph.
      text_siblings <- xml_trimmed_text(xml2::xml_parent(node))
      text_siblings != text
    }
  })
}

xml_trimmed_text <- function(node) {
  xml_text(node) |>
    paste0(collapse = "") |>
    trimws()
}
