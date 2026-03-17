test_that("simple add_sparkle - data.frame", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  small_mtcars <- mtcars[1,]

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      length(),
    0
  )

  doc |>
    add_sparkle(
      comment_id = 0,
      small_mtcars
    )

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      length(),
    1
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

test_that("simple add_sparkle - inline - value", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  node_to_update <- doc$rdocx$doc_obj$get() |>
    xml_find_all(".//w:commentRangeStart[@w:id=4]/ancestor::w:p")

  expect_equal(
    node_to_update |>  xml_text(),
    "Finally, lets insert text {{inline}}!"
  )

  doc |>
    add_sparkle(
      comment_id = 4,
      "A NEW VALUE"
    )

  expect_equal(
    node_to_update[[1]] |> xml_text(),
    "Finally, lets insert text A NEW VALUE!"
  )

  updated_comment <- doc$comments[doc$comments$comment_id == 4,]

  expect_false(
    check_valid_comment_p_node(updated_comment$docx_node[[1]])
  )

  expect_equal(
    xml_path(updated_comment$comment_node[[1]]),
    "/w:comment"
  )

})

test_that("simple add_sparkle - polishing failure", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  fake_object <- structure(1, class = "fake_object")

  expect_snapshot(error = TRUE,
    add_sparkle(
      docx = doc,
      comment_id = 0,
      fake_object,
      polish_error_continue = FALSE
    )
  )

  expect_snapshot(
    add_sparkle(
      docx = doc,
      comment_id = 0,
      fake_object,
      polish_error_continue = TRUE
    )
  )

})

test_that("simple add_sparkle - inline - invalid", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  node_to_update <- doc$rdocx$doc_obj$get() |>
    xml_find_all(".//w:commentRangeStart[@w:id=4]/ancestor::w:p")

  expect_equal(
    node_to_update |>  xml_text(),
    "Finally, lets insert text {{inline}}!"
  )

  expect_snapshot({
    doc |>
      add_sparkle(
        comment_id = 4,
        mtcars
      )
  })

})

test_that("regex add_sparkle - simple data.frame", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  small_mtcars <- mtcars[1,]

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      length(),
    0
  )

  doc |>
    add_sparkles_pattern(
      docx_text_pattern = regex("^[Ii]nsert$"),
      comment_text_func = function(...){
        small_mtcars ## just drop in a small data.frame
      }
    )

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      length(),
    2
  )

  updated_comments <- doc$comments[str_detect(doc$comments$docx_text, regex("^[Ii]nsert$")),]

  expect_false(
    any(updated_comments$docx_comment_content_node |> map_lgl(~check_valid_comment_p_node(.x)))
  )

  expect_equal(
    updated_comments$comment_node |> map_chr(~xml_path(.x)),
    c("/w:comment", "/w:comment")
  )

})

test_that("regex add_sparkle - parse comment metadata", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  small_mtcars1 <- mtcars[1,]
  small_mtcars1$make <- rownames(small_mtcars1)
  small_mtcars2 <- mtcars[2,]
  small_mtcars2$make <- rownames(small_mtcars2)

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      length(),
    0
  )

  doc |>
    add_sparkles_pattern(
      docx_text_pattern = regex("^[Ii]nsert$"),
      comment_text_func = function(comment_text, ...){
        if(grepl("Object",comment_text)){
          small_mtcars1 ## just drop in a small data.frame
        }else{
          small_mtcars2
        }
      }
    )


  table_content <- doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl")

  expect_equal(
    table_content |>
      length(),
    2
  )

  ## confirm values are as expected
  expect_equal(
    table_content |>
      map(~xml_find_all(.x, ".//w:r") |> xml_text()),
    list(
      c(names(small_mtcars1), as.character(unlist(small_mtcars1))),
      c(names(small_mtcars2), as.character(unlist(small_mtcars2)))
    )
  )

  updated_comments <- doc$comments[str_detect(doc$comments$docx_text, regex("^[Ii]nsert$")),]

  expect_false(
    any(updated_comments$docx_comment_content_node |> map_lgl(~check_valid_comment_p_node(.x)))
  )

  expect_equal(
    updated_comments$comment_node |> map_chr(~xml_path(.x)),
    c("/w:comment", "/w:comment")
  )

})

test_that("simple add_sparkle, updated value - data.frame", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_sparkled_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  small_mtcars <- mtcars[1,]
  small_mtcars2 <- mtcars[2,]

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
      xml_text(),
    c("mpgcyldisphpdratwtqsecvsamgearcarb", "2161601103.92.6216.460144")
  )

  doc |>
    add_sparkle(
      comment_id = 0,
      small_mtcars2
    )

  # Does not add an additional table
  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      length(),
    1
  )

  ## replaces content though
  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//w:tbl") |>
      xml_find_all(".//w:tr") |>
      xml_text(),
    c("mpgcyldisphpdratwtqsecvsamgearcarb", "2161601103.92.87517.020144")
  )

})

test_that("simple add_sparkle, updated value - inline - value", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_sparkled_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  node_to_update <- doc$rdocx$doc_obj$get() |>
    xml_find_all(".//w:commentRangeStart[@w:id=4]/ancestor::w:p")

  expect_equal(
    node_to_update[[1]] |> xml_text(),
    "Finally, lets insert text A NEW VALUE!"
  )

  doc |>
    add_sparkle(
      comment_id = 4,
      "TEST REPLACEMENT INLINE"
    )

  expect_equal(
    node_to_update[[1]] |> xml_text(),
    "Finally, lets insert text TEST REPLACEMENT INLINE!"
  )

})

test_that("simple add_sparkle - png", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//a:blip",  ns = c(a = "http://schemas.openxmlformats.org/drawingml/2006/main")) |>
      length(),
    0
  )

  tmp_png <- tempfile(fileext = ".png")
  png(tmp_png)
  plot(c(1,2,3,4),c(4,3,2,1))
  dev.off()

  original_docx_comment_content_node <- doc$comments[doc$comments$comment_id == 0,]$docx_comment_content_node[[1]] |>
    as.character()

  doc <- doc |>
    add_sparkle(
      comment_id = 0,
      polish::as_file(tmp_png)
    )

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//a:blip") |>
      length(),
    1
  )

  tmp_docx <- tempfile(fileext = ".docx")
  save_docx(doc, tmp_docx)

  expect_equal(
    doc$rdocx$doc_obj$get() |>
      xml_find_all(".//a:blip") |>
      length(),
    1
  )

  updated_comment <- doc$comments[doc$comments$comment_id == 0,]

  expect_false(
    identical(
      updated_comment$docx_comment_content_node[[1]] |> as.character(),
      original_docx_comment_content_node
    )
  )

  expect_equal(
    xml_path(updated_comment$comment_node[[1]]),
    "/w:comment"
  )

})
