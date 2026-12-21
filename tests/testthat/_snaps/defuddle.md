# local Defuddle reports extractor failures

    Code
      fetch_defuddled_markdown_local("https://example.com/article", runner = function(
        args, timeout) {
        list(status = 1L, stderr = "Can't read the page")
      })
    Condition
      Error in `fetch_defuddled_markdown_local()`:
      ! Local Defuddle extraction failed.
      x Can't read the page
