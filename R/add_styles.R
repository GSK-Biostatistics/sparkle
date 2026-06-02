#' Add styles
#'
#' @param docx a `docx_container` object, as created by [load_docx()]
#' @param ... variable number of objects that can be converted to styles with
#'   [style_make()]
#' @param styles a list of [docx_style] objects, probably made by [style_make()]
#' @param replace if `TRUE` the style is added even if it already exists in the
#'   'Word' document
#' @param verbose if `TRUE` the function is chatty
#'
#' @returns the `docx_container`, invisibly, with the styles written to the
#'   underlying 'Word' document.
#'
#' @inheritParams rlang::args_error_context
#'
#' @export
style_add <- function(
  docx,
  ...,
  styles,
  replace = TRUE,
  verbose = FALSE,
  error_call = current_env()
) {
  styles <- to_styles(..., styles = styles, error_call = error_call)

  # start by reading the xml file containing the current styles
  style_file <- file.path(docx$rdocx$package_dir, "word", "styles.xml")
  style_xml <- read_xml(style_file)

  attempt <- function(code, what = c("add", "replace"), id) {
    tryCatch(code, error = function(e) {
      what <- match.arg(what)
      cli::cli_abort(
        call = error_call,
        parent = e,
        c(
          "Failed to {what} style {id}."
        )
      )
    })
  }

  for (style in styles) {
    id <- style$id
    existing <- xml_find_first(
      style_xml,
      glue::glue('.//w:style[@w:styleId="{id}"]')
    )
    exists <- !inherits(existing, "xml_missing")

    if (exists) {
      if (isTRUE(replace)) {
        attempt(
          xml_replace(existing, style$node),
          what = "replace",
          id = style$id
        )
      } else {
        if (verbose) {
          cli::cli_inform(
            call = error_call,
            c(
              "Attempted to add a style that already exists, '{id}'.",
              i = "If this is what you want, please use {.code replace = TRUE}."
            )
          )
        }
      }
    } else {
      attempt(xml_add_child(style_xml, style$node), what = "add", id = style$id)
    }
  }

  # write the xml back into the file and load it into the object
  write_xml(style_xml, file = style_file)
  docx$rdocx$styles <- officer__read_docx_styles(docx$rdocx$package_dir)

  docx
}

#' Extract a style
#'
#' @param docx a `docx_container`
#' @param id id of the style to extract
#'
#' @returns an `xml_node` for the matching style, or an `xml_missing` node if
#'   no style with that id exists.
#'
#' @export
style_get <- function(docx, id) {
  style_file <- file.path(docx$rdocx$package_dir, "word", "styles.xml")
  style_xml <- read_xml(style_file)
  xml_find_first(style_xml, glue::glue('.//w:style[@w:styleId="{id}"]'))
}


#' A style to add to a docx object
#'
#' @param node either a string or an `xml_node`, e.g. as created by
#'   [polish::as_xml_node()]
#' @inheritParams rlang::args_error_context
#'
#' @returns a `docx_style` object (a named list with class `docx_style`
#'   containing elements `id` and `node`).
#'
#' @export
style_make <- function(node, error_call = current_env()) {
  if (inherits(node, "docx_style")) {
    return(node)
  }

  if (is.character(node)) {
    node <- polish::as_xml_node(node, ns = "word", error_call = error_call)
  }

  id <- xml_attr(node, "styleId")

  structure(
    list(id = id, node = node),
    class = "docx_style"
  )
}

#' Print a docx_style object
#'
#' @param x a `docx_style` object
#' @param ... additional arguments passed to [format()]
#'
#' @returns `x`, invisibly.
#'
#' @export
print.docx_style <- function(x, ...) {
  writeLines(format(x$node, ...))
  invisible(x)
}

to_styles <- function(..., styles, error_call = caller_env()) {
  if (missing(styles)) {
    styles <- map(list2(...), style_make, error_call = error_call)
  } else {
    for (style in styles) {
      check_style(style, error_call = error_call)
    }
  }
  styles
}

check_style <- function(style, error_call = caller_env()) {
  if (!inherits(style, "docx_style")) {
    cli::cli_abort(
      call = error_call,
      c(
        "{.arg style} must be a {.cls docx_style}, not {.obj_type_friendly {style}}."
      )
    )
  }

  if (!is_string(style$id) || !inherits(style$node, "xml_node")) {
    cli::cli_abort(
      call = error_call,
      c(
        "Malformed {.cls docx_style} object. ",
        i = "$id must be a single string",
        i = "$node must be an {.cls xml_node}",
        i = "Was this object created by {.fn docx_style} ?"
      )
    )
  }

  style
}
