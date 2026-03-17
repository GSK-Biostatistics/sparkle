### Code to geenrate basic_spakle_doc_with_sparkled_comments

library(sparkle)


docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

doc <- load_docx(docx_path)

doc |>
  add_sparkle(
    comment_id = 0,
    small_mtcars
  )

doc |>
  add_sparkle(
    comment_id = 4,
    "A NEW VALUE"
  )

save_docx(
  doc,
  testthat::test_path("test_resources/basic_sparkle_doc_with_sparkled_comments.docx")
)

