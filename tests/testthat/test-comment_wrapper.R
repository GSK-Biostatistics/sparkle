test_that("Add comments to content via sparkle_comment_wrapper - simple text", {

  docx <- load_template_docx("new content")
  comment <- get_comment_id(docx, id = 0)

  ## Length one content
  content <- polish_content("This Text", type = "word")

  comment_wrapped_content <- sparkle_comment_wrapper(
    docx = docx,
    content = content,
    comment = comment,
    content_hash = "123456"
    )

  ## add nodes before and after the original ooxml
  expect_equal(length(comment_wrapped_content$sparkle_content), length(content) + 2)

  ## Expect only a single instance of this comment range start
  xml_find_all(comment_wrapped_content$sparkle_content, ".//w:commentRangeStart") |>
    as.character() |>
    expect_equal("<w:commentRangeStart w:id=\"0\"/>")

  ## Expect only a single instance of this comment range end
  xml_find_all(comment_wrapped_content$sparkle_content, ".//w:commentRangeEnd") |>
    as.character() |>
    expect_equal("<w:commentRangeEnd w:id=\"0\"/>")

  ## Expect only a single instance of this comment reference
  xml_find_all(comment_wrapped_content$sparkle_content, ".//w:commentReference") |>
    as.character() |>
    expect_equal("<w:commentReference w:id=\"0\"/>")

})

test_that("Add comments to content via sparkle_comment_wrapper - simple df", {

  docx <- load_template_docx("new content")
  comment <- get_comment_id(docx, id = 0)

  content <- polish_content(mtcars, type = "word")

  comment_wrapped_content <- sparkle_comment_wrapper(
    docx = docx,
    content = content,
    comment = comment,
    content_hash = "123456"
  )

  ## add nodes before and after the original ooxml only
  expect_equal(length(comment_wrapped_content$sparkle_content), length(content) + 2)


  ## Expect only a single instance of this comment range start
  xml_find_all(comment_wrapped_content$sparkle_content, ".//w:commentRangeStart") |>
    as.character() |>
    expect_equal("<w:commentRangeStart w:id=\"0\"/>")

  ## Expect only a single instance of this comment range end
  xml_find_all(comment_wrapped_content$sparkle_content, ".//w:commentRangeEnd") |>
    as.character() |>
    expect_equal("<w:commentRangeEnd w:id=\"0\"/>")

  ## Expect only a single instance of this comment reference
  xml_find_all(comment_wrapped_content$sparkle_content, ".//w:commentReference") |>
    as.character() |>
    expect_equal("<w:commentReference w:id=\"0\"/>")

})

test_that("Add comments to content via sparkle_comment_wrapper - flextable with caption", {

  docx <- load_template_docx("new content")
  comment <- get_comment_id(docx, id = 0)

  mtcars_ft <- flextable::flextable(mtcars) |>
    flextable::set_caption("Motor Trend Cars")

  content <- polish_content(mtcars_ft, type = "word")

  comment_wrapped_content <- sparkle_comment_wrapper(
    docx = docx,
    content = content,
    comment = comment,
    content_hash = "123456"
  )

  ## add nodes before and after the original ooxml
  expect_equal(length(comment_wrapped_content$sparkle_content), length(content) + 2)

  xml_find_all(comment_wrapped_content$sparkle_content, ".//w:commentRangeStart") |>
    as.character() |>
    expect_equal("<w:commentRangeStart w:id=\"0\"/>")

  xml_find_all(comment_wrapped_content$sparkle_content, ".//w:commentRangeEnd") |>
    as.character() |>
    expect_equal("<w:commentRangeEnd w:id=\"0\"/>")

  ## Expect only a single instance of this comment reference
  xml_find_all(comment_wrapped_content$sparkle_content, ".//w:commentReference") |>
    as.character() |>
    expect_equal("<w:commentReference w:id=\"0\"/>")

})


test_that("Add comments to content via sparkle_comment_wrapper - uses same id as comment replacement", {

  docx <- load_template_docx(c("new content 0", "new comment 1"))
  comment0 <- get_comment_id(docx, id = 0)
  comment1 <- get_comment_id(docx, id = 1)

  ## Length one content
  content <- polish_content("This Text", type = "word")

  comment_wrapped_content0 <- sparkle_comment_wrapper(
    docx = docx,
    content = content,
    comment = comment0,
    content_hash = "123456"
  )

  comment_wrapped_content1 <- sparkle_comment_wrapper(
    docx = docx,
    content = content,
    comment = comment1,
    content_hash = "123456"
  )

  ## add nodes before and after the original ooxml
  expect_equal(length(comment_wrapped_content0$sparkle_content), length(content) + 2)
  expect_equal(length(comment_wrapped_content1$sparkle_content), length(content) + 2)

  ## Expect only a commentRangeStart with id 0
  xml_find_all(comment_wrapped_content0$sparkle_content, ".//w:commentRangeStart") |>
    xml_attr("id") |>
    expect_equal("0")

    ## Expect only a commentRangeStart with id 1
    xml_find_all(comment_wrapped_content1$sparkle_content, ".//w:commentRangeStart") |>
      xml_attr("id") |>
      expect_equal("1")


})
