test_that("simple add_sparkle - locked - data.frame", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  small_mtcars1 <- mtcars[1,]
  small_mtcars2 <- mtcars[2,]

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      length(),
    0
  )

  doc |>
    add_sparkle(
      comment_id = 0,
      small_mtcars1,
      lock = TRUE
    )

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      length(),
    1
  )

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      xml2::xml_parent() |>
      xml_name(),
    "sdtContent"
  )

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      xml2::xml_parent() |>
      xml2::xml_parent() |>
      xml_name(),
    "sdt"
  )

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      xml2::xml_parent() |>
      xml2::xml_siblings() |>
      as.character(),
    "<w:sdtPr>\n  <w:id w:val=\"999999\"/>\n  <w:lock w:val=\"contentLocked\"/>\n</w:sdtPr>"
  )



  updated_comment <- doc$comments[doc$comments$comment_id == 0,]

  expect_false(
    check_valid_comment_p_node(updated_comment$docx_comment_content_node[[1]])
  )

  expect_equal(
    xml_path(updated_comment$comment_node[[1]]),
    "/w:comment"
  )


})

test_that("simple add_sparkle - locked - data.frame - updated", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  small_mtcars1 <- mtcars[1,]
  small_mtcars2 <- mtcars[2,]

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      length(),
    0
  )

  doc <- doc |>
    add_sparkle(
      comment_id = 0,
      small_mtcars1,
      lock = TRUE
    )

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      length(),
    1
  )

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      xml_find_all(".//w:tr") |>
      (\(.x){.x[[2]]})() |>
      xml_find_all(".//w:r") |>
      xml_text(),
    small_mtcars1 |> as.character()
  )

  # temp_docx <- tempfile(fileext = ".docx")
  # save_docx(doc, temp_docx)

  doc <- doc |>
    add_sparkle(
      comment_id = 0,
      small_mtcars2,
      lock = TRUE
    )

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      length(),
    1
  )

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      xml_find_all(".//w:tr") |>
      (\(.x){.x[[2]]})() |>
      xml_find_all(".//w:r") |>
      xml_text(),
    small_mtcars2 |> as.character()
  )

})

