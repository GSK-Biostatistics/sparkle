
test_that("Loading docx works - with comments", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  expect_equal(load_output, character())

  expect_s3_class(
    doc,
    "docx_container"
  )

  expect_equal(
    doc$comments$docx_text,
    c("{{object}}", "{{file}}", "Insert", "Insert", "{{inline}}")
  )

  expect_equal(
    doc$comments$comment_text ,
    c("mtcars", "inst/test_file.txt", "Object new_df", "File My_File_123.txt","MY_VALUE")
  )

})

test_that("Loading docx works - no comments", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_sans_comments.docx")

  expect_warning(
    doc <- load_docx(docx_path),
    "No comments are listed with the document"
  )

  expect_s3_class(
    doc,
    "docx_container"
  )

  expect_equal(
    doc$comments$docx_text,
    character()
  )

  expect_equal(
    doc$comments$comment_text ,
    character()
  )

})

test_that("Loading docx works - empty path", {

  expect_warning(
    doc <- load_docx(),
    "No comments are listed with the document"
  )

  expect_s3_class(
    doc,
    "docx_container"
  )

  expect_equal(
    doc$comments$docx_text,
    character()
  )

  expect_equal(
    doc$comments$comment_text ,
    character()
  )

})

test_that("Saving docx works - with comments", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_sans_comments.docx")

  suppressWarnings({
    doc <- load_docx(docx_path)
  })

  new_doc_path <- tempfile(fileext = ".docx")

  expect_false(file.exists(new_doc_path))

  save_docx(doc, new_doc_path)

  expect_true(file.exists(new_doc_path))

})


test_that("Saving docx works - no comments", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  new_doc_path <- tempfile(fileext = ".docx")

  expect_false(file.exists(new_doc_path))

  save_docx(doc, new_doc_path)

  expect_true(file.exists(new_doc_path))

})

test_that("Saving docx works - with sparkled comments", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  suppressWarnings({
    doc <- load_docx(docx_path)

    for(comment_i in comments_df(doc)$comment_id){
      doc <- add_sparkle(docx = doc, comment_id = comment_i, value = "1")
    }

  })

  new_doc_path <- tempfile(fileext = ".docx")

  expect_false(file.exists(new_doc_path))

  save_docx(doc, new_doc_path, internal_save_method = FALSE)

  expect_true(file.exists(new_doc_path))

})
