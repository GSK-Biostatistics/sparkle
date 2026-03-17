test_that("adding styles that exist, with replace = TRUE", {
  docx <- load_docx(warn = FALSE)
  expect_equal(style_get(docx, "Normal") |> xml_attr("default"), "1")

  docx <- docx |>
    style_add(
      '<w:style w:type = "paragraph" w:default = "42" w:styleId="Normal" />'
    )

  expect_equal(style_get(docx, "Normal") |> xml_attr("default"), "42")
})

test_that("refuse to add styles with replace = FALSE", {
  docx <- load_docx(warn = FALSE)
  expect_equal(style_get(docx, "Normal") |> xml_attr("default"), "1")

  expect_snapshot(error = FALSE,
    docx <- style_add(docx, replace = FALSE, verbose = TRUE,
      '<w:style w:type = "paragraph" w:default = "42" w:styleId="Normal" />'
    )
  )
})

test_that("adding styles that don't exist", {
  docx <- load_docx(warn = FALSE)
  expect_s3_class(style_get(docx, "captiontable"), "xml_missing")

  style_captiontable <- style_make(paste("<w:style w:type=\"paragraph\"",
     "w:customStyle=\"1\"",
     "w:styleId=\"captiontable\">",
     "<w:name w:val=\"caption:table\"/>",
     "<w:basedOn w:val=\"captionfigure\"/>",
     "<w:next w:val=\"tabletext\"/>",
     "<w:rsid w:val=\"00CA1869\"/>",
     "</w:style>"
  ))

  docx <- docx |>
    style_add(style_captiontable)

  expect_equal(style_get(docx, "captiontable") |> xml_attr("customStyle"), "1")
  expect_equal(style_get(docx, "captiontable") |> xml_find_first(".//w:basedOn") |> xml_attr("val"), "captionfigure")
})
