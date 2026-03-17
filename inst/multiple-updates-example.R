
temp_word_1 <- tempfile(fileext = ".docx")
temp_word_2 <- tempfile(fileext = ".docx")
temp_word_3 <- tempfile(fileext = ".docx")
temp_word_4 <- tempfile(fileext = ".docx")

load_docx(testthat::test_path("test_resources/basic_sparkle_doc_with_comments.docx")) |>
  add_sparkle(0, mtcars[1:2,1:3]) |>
  add_sparkle(4, 1.0) |>
  save_docx(temp_word_1)

shell.exec(temp_word_1)


## update content
load_docx(temp_word_1) |>
  add_sparkle(0, mtcars[3:5,1:10]) |>
  add_sparkle(4, "test test 1234 test") |>
  save_docx(temp_word_2)

shell.exec(temp_word_2)

library(ggplot2)

## update content again
load_docx(temp_word_2) |>
  add_sparkle(4, "test test 1234 test") |>
  add_sparkle(2, ggplot(diamonds, aes(x = carat)) + geom_histogram()) |>
  save_docx(temp_word_3)

shell.exec(temp_word_3)

## update content again, again
load_docx(temp_word_3) |>
  add_sparkle(0, mtcars[5,1:10]) |>
  add_sparkle(4, "flarbmarg") |>
  add_sparkle(2, ggplot(diamonds, aes(x = carat, y = price)) + geom_point()) |>
  save_docx(temp_word_4)

shell.exec(temp_word_4)
