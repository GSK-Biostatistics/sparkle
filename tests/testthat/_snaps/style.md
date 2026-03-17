# refuse to add styles with replace = FALSE

    Code
      docx <- style_add(docx, replace = FALSE, verbose = TRUE,
        "<w:style w:type = \"paragraph\" w:default = \"42\" w:styleId=\"Normal\" />")
    Message
      Attempted to add a style that already exists, 'Normal'.
      i If this is what you want, please use `replace = TRUE`.

