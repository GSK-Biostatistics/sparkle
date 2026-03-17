# simple add_sparkle - polishing failure

    Code
      add_sparkle(docx = doc, comment_id = 0, fake_object, polish_error_continue = FALSE)
    Condition
      Error in `polish_content()`:
      ! Cannot polish content for word documents.
      Caused by error in `polish_content_word()`:
      ! No available method for objects of type <fake_object>.

---

    Code
      add_sparkle(docx = doc, comment_id = 0, fake_object, polish_error_continue = TRUE)
    Message
      Attempted to polish content at comment `0`.
      Caused by error in `polish_content()`:
      ! Cannot polish content for word documents.
      Caused by error in `polish_content_word()`:
      ! No available method for objects of type <fake_object>.

# simple add_sparkle - inline - invalid

    Code
      add_sparkle(doc, comment_id = 4, mtcars)
    Message
      Attempted to add polished content at comment `4`.
      Caused by error in `check_content_xml_inline_valid()`:
      ! Polished content for inline use can only be tags of type r, not: `tbl`

