test_that("listing comments from document works", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  expect_equal(
    comments_df(doc),
    tibble(
      comment_id = c("0", "1", "2", "3","4"),
      docx_text = c("{{object}}", "{{file}}", "Insert", "Insert","{{inline}}"),
      comment_text = c("mtcars", "inst/test_file.txt", "Object new_df", "File My_File_123.txt","MY_VALUE"),
      comment_author = c("Ellis Hughes", "Ellis Hughes", "Ellis Hughes", "Ellis Hughes","Ellis Hughes")
    )
  )

  expect_equal(
    doc$comments$docx_comment_content_node |> map(length) |> unlist(),
    c(1,1,1,1,1)
  )

  expect_snapshot(
    doc$comments$docx_comment_content_node |>
      map_chr(function(x)
        as.character(x) |>
          gsub(
            pattern = "(paraId|textId|rsidR|rsidRDefault|rsidP)=\".*?\"",
            replacement = "\\1=\"ID\"",
            x = _
            )
      )
  )

})

test_that("listing comments from document works", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_sans_comments.docx")

  suppressWarnings({
    doc <- load_docx(docx_path)
  })

  expect_equal(
    comments_df(doc),
    tibble(
      comment_id = character(0),
      docx_text = character(0),
      comment_text = character(0),
      comment_author = character(0),
    )
  )

})

test_that("pull comment using id - valid", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  sparkle_comment <- get_comment_id(doc, id = 0)

  expect_s3_class(
    sparkle_comment,
    "sparkle_comment"
  )

  ## drop nodes since those pointers change
  expect_equal(
    sparkle_comment[-c(5:7)],
    list(comment_id = "0",
         docx_text = "{{object}}",
         comment_text = "mtcars",
         comment_author = "Ellis Hughes",
         comment_inline = FALSE,
         docx_previous_content_metadata = list(
           list(previous_content = FALSE,
                docx_text = NULL,
                content_hash = NULL,
                is_inline = NULL)
           )
         )
  )

  ## check last three are xml_nodes
  expect_equal(
    map(sparkle_comment[c(5:7)], ~class(.x[[1]])),
    list(comment_node = "xml_node",
         docx_node = "xml_nodeset",
         docx_comment_content_node = "xml_nodeset"
         )
  )

})

test_that("pull comment using id - inline", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  sparkle_comment <- get_comment_id(doc, id = 4)

  expect_s3_class(
    sparkle_comment,
    "sparkle_comment"
  )

  ## drop nodes since those pointers change
  expect_equal(
    sparkle_comment[-c(5:7)],
    list(comment_id = "4",
         docx_text = "{{inline}}",
         comment_text = "MY_VALUE",
         comment_author = "Ellis Hughes",
         comment_inline = TRUE,
         docx_previous_content_metadata = list(
           list(previous_content = FALSE, docx_text = NULL, content_hash = NULL, is_inline = NULL)
         )
    )
  )

  ## check last three are xml_nodes
  expect_equal(
    map(sparkle_comment[c(5:7)], ~class(.x[[1]])),
    list(comment_node = "xml_node",
         docx_node = "xml_nodeset",
         docx_comment_content_node = "xml_nodeset"
    )
  )

})

test_that("pull comment using id - invalid", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")

  load_output <- capture.output({
    doc <- load_docx(docx_path)
  })

  expect_error(
    get_comment_id(doc, id = 123456)
  )

})

test_that("pull comment of previously inserted content using id - valid", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")
  docx_processed_path <- tempfile(fileext = ".docx")

  load_output <- capture.output({

    load_docx(docx_path) |>
      add_sparkle(0, "my value") |>
      save_docx(docx_processed_path)
    doc <- load_docx(docx_processed_path)
  })

  sparkle_comment <- get_comment_id(doc, id = 0)

  expect_s3_class(
    sparkle_comment,
    "sparkle_comment"
  )

  ## drop nodes since those pointers change
  expect_equal(
    sparkle_comment[-c(5:7)],
    list(comment_id = "0",
         docx_text = "{{object}}",
         comment_text = "mtcars",
         comment_author = "Ellis Hughes",
         comment_inline = FALSE,
         docx_previous_content_metadata = list(list(
           docx_text = "{{object}}",
           content_hash = "10d3d814f498357aedd67c9e20785977",
           is_inline = "FALSE",
           previous_content = TRUE
           ))
    )
  )

  ## check last three are xml_nodes
  expect_equal(
    map(sparkle_comment[c(5:7)], ~class(.x[[1]])),
    list(comment_node = "xml_node",
         docx_node = "xml_nodeset",
         docx_comment_content_node = "xml_nodeset"
    )
  )

})

test_that("pull comment of previously inserted content using id - inline", {

  docx_path <- testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")
  docx_processed_path <- tempfile(fileext = ".docx")

  load_output <- capture.output({
    load_docx(docx_path) |>
      add_sparkle(4, "my value") |>
      save_docx(docx_processed_path)
    doc <- load_docx(docx_processed_path)
  })

  sparkle_comment <- get_comment_id(doc, id = 4)

  expect_s3_class(
    sparkle_comment,
    "sparkle_comment"
  )

  ## drop nodes since those pointers change
  expect_equal(
    sparkle_comment[-c(5:7)],
    list(comment_id = "4",
         docx_text = "{{inline}}",
         comment_text = "MY_VALUE",
         comment_author = "Ellis Hughes",
         comment_inline = TRUE,
         docx_previous_content_metadata = list(list(
           docx_text = "{{inline}}",
           content_hash = "10d3d814f498357aedd67c9e20785977",
           is_inline = "TRUE",
           previous_content = TRUE
         ))
    )
  )

  ## check last three are xml_nodes
  expect_equal(
    map(sparkle_comment[c(5:7)], ~class(.x[[1]])),
    list(comment_node = "xml_node",
         docx_node = "xml_nodeset",
         docx_comment_content_node = "xml_nodeset"
    )
  )

})

test_that("get comment_id to a word document with 0 previous comments",{

  temp_word <- tempfile(fileext = ".docx")
  officer::read_docx() %>% print(target = temp_word)

  temp_docx <- load_docx() %>% suppressWarnings()

  ## with no comments existing, should return 1
  expect_equal(new_comment_id(temp_docx), 1)

  ## Add a comment
  new_comment_metadata <- add_comment_to_docx_container(temp_docx, "My new text")

  ## once comment has been added, should now be comment id #2
  expect_equal(new_comment_id(temp_docx), 2)

})

test_that("get comment_id to a word document with the xml being oddly ordered",{

  temp_docx <- load_docx() %>% suppressWarnings()

  ## Add comments
  comment_info <- add_comment_to_docx_container(temp_docx, "My new text - id 3", comment_id = 3)
  comment_info <- add_comment_to_docx_container(temp_docx, "My new text - id 1", comment_id = 1)
  comment_info <- add_comment_to_docx_container(temp_docx, "My new text - id 2", comment_id = 2)

  ## confirm document comment xml order is 3,1,2

  temp_docx$comment_xml |>
    xml_children() |>
    xml_text()|>
    expect_equal(
      c("My new text - id 3", "My new text - id 1", "My new text - id 2")
    )

  ## once comment has been added, should now be comment id #4
  expect_equal(new_comment_id(temp_docx), 4)

})

test_that("comment_df() errors on not docx", {
  expect_snapshot(error = TRUE, comments_df(mtcars))
})

test_that("get_comment_id() errors on not docx", {
  expect_snapshot(error = TRUE, get_comment_id(mtcars, 1))
})
