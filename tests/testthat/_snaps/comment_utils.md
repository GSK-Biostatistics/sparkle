# listing comments from document works

    Code
      map_chr(doc$comments$docx_comment_content_node, function(x) gsub(pattern = "(paraId|textId|rsidR|rsidRDefault|rsidP)=\".*?\"",
        replacement = "\\1=\"ID\"", x = as.character(x)))
    Output
      [1] "<w:p w14:paraId=\"ID\" w14:textId=\"ID\" w:rsidR=\"ID\" w:rsidRDefault=\"ID\">\n  <w:commentRangeStart w:id=\"0\"/>\n  <w:r>\n    <w:t>{{</w:t>\n  </w:r>\n  <w:r w:rsidR=\"ID\">\n    <w:t>object</w:t>\n  </w:r>\n  <w:r>\n    <w:t>}}</w:t>\n  </w:r>\n  <w:commentRangeEnd w:id=\"0\"/>\n  <w:r>\n    <w:rPr>\n      <w:rStyle w:val=\"CommentReference\"/>\n    </w:rPr>\n    <w:commentReference w:id=\"0\"/>\n  </w:r>\n</w:p>"                                                  
      [2] "<w:p w14:paraId=\"ID\" w14:textId=\"ID\" w:rsidR=\"ID\" w:rsidRPr=\"008B2DC3\" w:rsidRDefault=\"ID\" w:rsidP=\"ID\">\n  <w:commentRangeStart w:id=\"1\"/>\n  <w:r>\n    <w:t>{{file}}</w:t>\n  </w:r>\n  <w:commentRangeEnd w:id=\"1\"/>\n  <w:r w:rsidR=\"ID\" w:rsidRPr=\"008B2DC3\">\n    <w:rPr>\n      <w:rStyle w:val=\"CommentReference\"/>\n    </w:rPr>\n    <w:commentReference w:id=\"1\"/>\n  </w:r>\n</w:p>"                                                               
      [3] "<w:p w14:paraId=\"ID\" w14:textId=\"ID\" w:rsidR=\"ID\" w:rsidRDefault=\"ID\" w:rsidP=\"ID\">\n  <w:commentRangeStart w:id=\"2\"/>\n  <w:r>\n    <w:t>Insert</w:t>\n  </w:r>\n  <w:commentRangeEnd w:id=\"2\"/>\n  <w:r>\n    <w:rPr>\n      <w:rStyle w:val=\"CommentReference\"/>\n    </w:rPr>\n    <w:commentReference w:id=\"2\"/>\n  </w:r>\n</w:p>"                                                                                                                              
      [4] "<w:p w14:paraId=\"ID\" w14:textId=\"ID\" w:rsidR=\"ID\" w:rsidRDefault=\"ID\" w:rsidP=\"ID\">\n  <w:commentRangeStart w:id=\"3\"/>\n  <w:r>\n    <w:t>Insert</w:t>\n  </w:r>\n  <w:commentRangeEnd w:id=\"3\"/>\n  <w:r>\n    <w:rPr>\n      <w:rStyle w:val=\"CommentReference\"/>\n    </w:rPr>\n    <w:commentReference w:id=\"3\"/>\n  </w:r>\n</w:p>"                                                                                                                              
      [5] "<w:p w14:paraId=\"ID\" w14:textId=\"ID\" w:rsidR=\"ID\" w:rsidRDefault=\"ID\" w:rsidP=\"ID\">\n  <w:r>\n    <w:t xml:space=\"preserve\">Finally, lets insert text </w:t>\n  </w:r>\n  <w:commentRangeStart w:id=\"4\"/>\n  <w:r>\n    <w:t>{{inline}}</w:t>\n  </w:r>\n  <w:commentRangeEnd w:id=\"4\"/>\n  <w:r>\n    <w:rPr>\n      <w:rStyle w:val=\"CommentReference\"/>\n    </w:rPr>\n    <w:commentReference w:id=\"4\"/>\n  </w:r>\n  <w:r>\n    <w:t>!</w:t>\n  </w:r>\n</w:p>"

# comment_df() errors on not docx

    Code
      comments_df(mtcars)
    Condition
      Error in `comments_df()`:
      ! `docx` must be a <docx_container>

# get_comment_id() errors on not docx

    Code
      get_comment_id(mtcars, 1)
    Condition
      Error in `get_comment_id()`:
      ! `docx` must be a <docx_container>

