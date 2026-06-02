#' Add object(s) at the comment(s)
#'
#' Given the comment, polish and insert the object at the given location in the
#' document.
#'
#' \code{add_sparkle()} is the main function for adding content at comments,
#' adding one at a time.
#'
#' \code{add_sparkles_pattern()} iterates over the comments in `docx_container`,
#' looking for comments where the document text matches \code{docx_text_pattern}, calling
#' \code{comment_text_func} to generate content and inserting it at each
#' matching comment location.
#'
#' @param docx a `docx_container`
#' @param comment_id the id of the comment to replace
#' @param value content to be polished and added to the document
#' @param ... arguments passed to the polish_content method
#' @param lock Should content added be "locked", meaning they are un-editable. Default is FALSE.
#' @param polish_error_continue boolean indicating whether to throw an error or
#'   just inform when polishing fails.
#'
#' @returns a `docx_container` with sparkled content.
#'
#' @importFrom rlang cnd_signal
#' @importFrom digest digest
#'
#' @rdname add_sparkle
#'
#' @examples
#'
#' library(ggplot2)
#'
#' temp_word_1 <- tempfile(fileext = ".docx")
#' temp_word_2 <- tempfile(fileext = ".docx")
#'
#' ## Initial addition of content
#' load_docx(system.file("example_docx/basic_sparkle_doc_with_comments.docx", package = "sparkle")) |>
#'   add_sparkle(0, mtcars[1:2,1:3]) |>
#'   add_sparkle(2, ggplot(diamonds, aes(x = carat)) + geom_histogram()) |>
#'   add_sparkle(4, 1.0) |>
#'   save_docx(temp_word_1)
#'
#' if(interactive()){
#'  shell.exec(temp_word_1)
#' }
#'
#' ## update content
#' load_docx(temp_word_1) |>
#'   add_sparkle(0, mtcars[3:5,1:10]) |>
#'   add_sparkle(2, ggplot(diamonds, aes(x = carat, y = price)) + geom_point()) |>
#'   add_sparkle(4, "test test 1234 test") |>
#'   save_docx(temp_word_2)
#'
#' if(interactive()){
#'  shell.exec(temp_word_2)
#' }
#'
#'
#' @export
add_sparkle <- function(
  docx,
  comment_id,
  value,
  ...,
  lock = FALSE,
  polish_error_continue = TRUE
) {
  comment <- get_comment_id(docx, id = comment_id)
  tryCatch(
    {
      if (comment$comment_inline) {
        content_xml <- polish_content_wrapper(
          value,
          type = "word",
          ...,
          docx = docx,
          comment = comment,
          inline = comment$comment_inline
        )
        check_content_xml_inline_valid(content_xml)
      } else {
        content_xml <- polish_content_wrapper(
          value,
          type = "word",
          ...,
          docx = docx
        )
      }
      docx <- add_polished_content_at_comment(
        docx,
        comment,
        content_xml,
        content_hash = digest(value),
        lock = lock
      )
    },
    error = function(e) {
      if (inherits(e, "polish_content_error") & polish_error_continue) {
        cli_inform(
          "Attempted to polish content at comment {.code {comment_id}}.",
          class = "polish_inform",
          parent = e
        )
      } else if (
        inherits(e, "polished_inline_invalid") & polish_error_continue
      ) {
        cli_inform(
          "Attempted to add polished content at comment {.code {comment_id}}.",
          class = "polish_inform",
          parent = e
        )
      } else {
        cnd_signal(e)
      }
    }
  )
  invisible(docx)
}


#'
#' @param docx_text_pattern pattern to match on commented docx text to identify
#'   which comments are sparkle comments.
#'
#'   The default interpretation is a regular expression, as described in
#'   vignette("regular-expressions"). Use stringr::regex() for finer control of
#'   the matching behavior.
#'
#'   Match a fixed string (i.e. by comparing only bytes), using
#'   stringr::fixed(). This is fast, but approximate. Generally, for matching
#'   human text, you'll want stringr::coll() which respects character matching
#'   rules for the specified locale.
#'
#'   Match character, word, line and sentence boundaries with
#'   stringr::boundary(). An empty pattern, "", is equivalent to
#'   boundary("character")
#'
#' @param comment_text_func Function to parse a `sparkle_comment` object to
#'   identify what content to add. The first argument is "comment", which is the
#'   `sparkle_comment`. The `sparkle_comment` is generated from
#'   `get_comment_id()` as called within the `add_sparkles_pattern()`.
#'
#' @param ... arguments passed to comment_text_func and polish_content methods
#'
#' @param overwrite_previous_content should previously entered content that match the pattern be updated. Defaults to FALSE.
#' @param force_repolishing If content hash matches previously inserted content hash, should re-polishing occur?
#'
#' @importFrom dplyr filter
#' @importFrom stringr str_detect regex boundary coll fixed
#' @importFrom purrr map_lgl
#'
#' @rdname add_sparkle
#' @export
add_sparkles_pattern <- function(
  docx,
  docx_text_pattern = fixed("{{insert}}", ignore_case = TRUE),
  comment_text_func,
  ...,
  overwrite_previous_content = FALSE,
  force_repolishing = FALSE,
  polish_error_continue = TRUE
) {
  valid_comments <- docx$comments |>
    filter(str_detect(.data$docx_text, docx_text_pattern)) |>
    filter(map_lgl(
      .data$docx_comment_content_node,
      ~ check_valid_comment_p_node(.x)
    ))

  if (overwrite_previous_content) {
    valid_comments <- valid_comments |>
      filter(
        !map_lgl(
          .data$docx_previous_content_metadata,
          ~ .x[["previous_content"]]
        )
      )
  }

  for (comment_idx in seq_len(nrow(valid_comments))) {
    comment <- valid_comments[comment_idx, ]

    content <- comment_text_func(
      ...,
      comment_text = comment$comment_text,
      docx = docx
    )

    if (
      !identical(
        comment$docx_comment_content_node[["content_hash"]],
        digest(content)
      ) |
        force_repolishing
    ) {
      docx <- docx |>
        add_sparkle(
          comment_id = comment$comment_id,
          value = content,
          ...,
          polish_error_continue = polish_error_continue
        )
    }
  }

  invisible(docx)
}

#' Add provided xml into document at comment
#'
#' @param docx docx object
#' @param comment `sparkle_comment` object
#' @param content_xml string representing ooxml of content to be added to the
#'   document
#' @param content_hash Md5 Hashsum representing of the value that was convereted
#'   into ooxml
#'
#' @importFrom xml2 read_xml xml_children xml_add_sibling xml_replace
#' @noRd
add_polished_content_at_comment <- function(
  docx,
  comment,
  content_xml,
  content_hash = NULL,
  lock = FALSE
) {
  check_is(comment, "sparkle_comment")
  if (comment$comment_inline) {
    docx_comment_loc_node <- comment$docx_node[[1]]
  } else {
    docx_comment_loc_node <- comment$docx_comment_content_node[[1]]
  }
  sparkle_content_wrapped <- sparkle_comment_wrapper(
    docx,
    content_xml,
    comment,
    content_hash = content_hash,
    lock = lock
  )

  order_to_add_nodes <- rev(seq_along(sparkle_content_wrapped$sparkle_content))

  if (comment$comment_inline) {
    xml_remove_comment_detritus(
      comment$docx_comment_content_node[[1]],
      comment_id = comment$comment_id
    )
  }
  for (i in order_to_add_nodes) {
    suppressWarnings({
      xml_add_sibling(
        .x = docx_comment_loc_node[length(docx_comment_loc_node)],
        .value = sparkle_content_wrapped$sparkle_content[[i]],
        pos = "after"
      )
    })
  }
  xml_remove(docx_comment_loc_node)
  xml_remove(comment$comment_node[[1]])

  comment$comment_node[[1]] <- sparkle_content_wrapped$sparkle_comment
  comment$docx_comment_content_node <- read_comments__extract_comment_nodeset(
    docx$rdocx$doc_obj$get(),
    comment$comment_id
  )
  comment$docx_node <- read_comments__extract_docx_node(
    comment$comment_id,
    comment$docx_comment_content_node,
    comment$docx_previous_content_metadata
  )
  update_docx_sparkle_comment(
    docx,
    comment = comment,
    content_hash = content_hash
  )
}


#' Confirm that all content are just runs and not paragraphs or tables
#'
#' @param content_xml xml_nodeset
#'
#' @keywords internal
#' @noRd
check_content_xml_inline_valid <- function(content_xml) {
  content_node_names <- xml_name(content_xml)

  if (!all(content_node_names == "r")) {
    wrong <- setdiff(unique(content_node_names), "r")
    cli_abort(
      "Polished content for inline use can only be tags of type r, not: {.code {wrong}}",
      class = "polished_inline_invalid"
    )
  }
}

#' remove comment detritus from xml document if inline
#'
#' @param xml_p_node paragraph node containing comment
#' @param comment_id comment id number
#'
#' @importFrom xml2 xml_remove xml_find_all
#' @noRd
xml_remove_comment_detritus <- function(xml_p_node, comment_id) {
  paths <- c(
    ".//w:commentReference [@w:id={comment_id}]/ancestor::w:r",
    ".//w:commentRangeStart [@w:id='{comment_id}']",
    ".//w:commentRangeEnd[@w:id='{comment_id}']"
  )

  walk(paths, function(path) {
    xml_find_all(xml_p_node, xpath = glue(path)) |> xml_remove()
  })
}

#' Add metadata to document - Start/Opening
#'
#' Recording metadata as text runs that are invisible content ahead of the
#' actual sparkle content. Also marks the start area of the comment indicating
#' content to add
#'
#' @param comment sparkle_comment object
#' @param content_hash the md5 hash sum of the object being added
#'
#' @importFrom htmltools htmlEscape
#'
#' @noRd
sparkle_comment_wrapper <- function(
  docx,
  content,
  comment,
  content_hash,
  lock = FALSE
) {
  new_sparkle_comment <- add_comment_to_docx_container(
    docx = docx,
    text = c(
      paste0(
        "<w:p><w:pPr><w:pStyle w:val=\"CommentText\"/></w:pPr><w:r><w:rPr><w:rStyle w:val=\"CommentReference\"/></w:rPr><w:annotationRef/></w:r><w:r><w:t>",
        htmlEscape(comment$comment_text),
        "</w:t></w:r></w:p>"
      ),
      "<w:p><w:pPr><w:rPr><w:vanish/></w:rPr></w:pPr></w:p>",
      paste0(
        "<w:p><w:pPr><w:rPr><w:vanish/></w:rPr></w:pPr><w:r><w:rPr><w:vanish/></w:rPr><w:t>",
        c(
          "sparkle metadata - DO NOT EDIT:",
          paste0(
            c("docx_text", "content_hash", "is_inline"),
            "=",
            c(
              htmlEscape(comment$docx_text),
              content_hash,
              comment$comment_inline
            )
          )
        ),
        "</w:t></w:r></w:p>"
      )
    ),
    author = comment$comment_author,
    initials = "sparkled comment",
    comment_id = comment$comment_id,
    escape = FALSE
  )

  sparkle_wrapper_start <- paste0(
    "<w:commentRangeStart w:id=\"",
    new_sparkle_comment$id,
    "\"/>"
  )

  if (!comment$comment_inline) {
    sparkle_wrapper_start <-
      paste0(
        "<w:p><w:pPr><w:rPr><w:vanish/></w:rPr></w:pPr>",
        sparkle_wrapper_start,
        "</w:p>"
      )
  }

  if (lock) {
    sparkle_wrapper_start <- paste0(
      sparkle_wrapper_start,
      "<w:sdt><w:sdtPr><w:id w:val=\"999999\"/><w:lock w:val=\"contentLocked\"/></w:sdtPr><w:sdtContent>"
    )
  }

  sparkle_wrapper_end <- paste0(
    "<w:commentRangeEnd w:id=\"",
    new_sparkle_comment$id,
    "\"/>",
    "<w:r><w:rPr><w:vanish/></w:rPr><w:commentReference w:id=\"",
    new_sparkle_comment$id,
    "\"/></w:r>",
    ""
  )

  if (!comment$comment_inline) {
    sparkle_wrapper_end <- paste0(
      "<w:p><w:pPr><w:rPr><w:vanish/></w:rPr></w:pPr>",
      sparkle_wrapper_end,
      "</w:p>"
    )
  }

  if (lock) {
    sparkle_wrapper_end <- paste0(
      "</w:sdtContent></w:sdt>",
      sparkle_wrapper_end
    )
  }

  new_sparkled_content <- list(
    sparkle_wrapper_start,
    paste0(content, collapse = "\n"),
    sparkle_wrapper_end
  ) |>
    (\(.x) {
      do.call(paste0, .x)
    })() |>
    as_xml_nodeset()

  list(
    sparkle_content = new_sparkled_content,
    sparkle_comment = new_sparkle_comment$node
  )
}

#' Update docx_container comments df
#'
#' Update the content of comments tibble with the new content added to match comment
#' to what happens when reading sparkled content from a document
#'
#' @importFrom tibble as_tibble
#' @importFrom htmltools htmlEscape
#'
#' @noRd
update_docx_sparkle_comment <- function(docx, comment, content_hash) {
  comment$docx_previous_content_metadata[[1]] <- list(
    previous_content = TRUE,
    docx_text = htmlEscape(comment$docx_text),
    content_hash = content_hash,
    is_inline = comment$comment_inline
  )

  docx$comments[
    docx$comments$comment_id == comment$comment_id,
  ] <- as_tibble(unclass(comment))

  return(docx)
}
