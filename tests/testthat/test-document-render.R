testthat::test_that("rendered documents drop executable markup", {
  dirty <- paste0(
    "<p onclick='alert(1)'>Safe words</p>",
    "<script>alert(2)</script>",
    "<a href='javascript:alert(3)'>bad link</a>"
  )
  clean <- sanitize_rendered_html(dirty)

  testthat::expect_match(clean, "Safe words")
  testthat::expect_no_match(
    clean,
    "onclick|script|javascript:",
    ignore.case = TRUE
  )
})

testthat::test_that("rendered documents drop markup that browsers parse differently", {
  dirty <- c(
    "<p>Kept<!--><img src=x onerror=alert(1)>--> words</p>",
    "<noscript><!--</noscript><img src=x onerror=alert(2)>--></noscript>",
    "<textarea><!--</textarea><img src=x onerror=alert(3)>--></textarea>",
    "<title></title><img src=x onerror=alert(4)></title>",
    paste0(
      "<iframe src='https://www.youtube.com/embed/18PIeJoxYtc'>",
      "<p title='</iframe><img src=x onerror=alert(5)>'>text</p>",
      "</iframe>"
    ),
    "<p>Plain <?php echo 1; ?> text</p>"
  )

  clean <- vapply(dirty, sanitize_rendered_html, character(1))

  testthat::expect_no_match(clean, "onerror|<!--|<\\?", ignore.case = TRUE)
  testthat::expect_match(clean[[1L]], "Kept", fixed = TRUE)
  testthat::expect_match(clean[[5L]], "youtube-nocookie.com", fixed = TRUE)
})

testthat::test_that("an embedded video replaces the frame's own contents", {
  clean <- sanitize_rendered_html(paste0(
    "<iframe src='https://www.youtube.com/embed/18PIeJoxYtc'>",
    "<p>Your browser can't show frames.</p></iframe>"
  ))

  testthat::expect_match(clean, "youtube-nocookie.com", fixed = TRUE)
  testthat::expect_no_match(clean, "can't show frames", fixed = TRUE)
})

testthat::test_that("articles can't create app controls or components", {
  clean <- sanitize_rendered_html(paste0(
    "<shiny-markdown-stream content-segments='[]'>Kept words",
    "</shiny-markdown-stream>",
    "<a id='unsubscribe_feed' class='action-button btn' data-bs-toggle='modal'",
    " foo:bar='x' href='https://example.com/more'>More</a>",
    "<p role='button' tabindex='0' contenteditable data-value='1'>Text</p>"
  ))
  html <- xml2::read_html(paste0("<main>", clean, "</main>"))

  testthat::expect_identical(
    xml2::xml_name(xml2::xml_find_all(html, ".//main//*")),
    c("span", "a", "p")
  )
  testthat::expect_identical(
    xml2::xml_attrs(xml2::xml_find_first(html, ".//a"))[
      c("id", "href", "target", "rel")
    ],
    c(
      id = "user-content-unsubscribe_feed",
      href = "https://example.com/more",
      target = "_blank",
      rel = "noopener noreferrer"
    )
  )
  testthat::expect_no_match(
    clean,
    "shiny|action-button|data-|foo:bar|role|tabindex|contenteditable"
  )
  testthat::expect_match(clean, "Kept words", fixed = TRUE)
})

testthat::test_that("sanitizing an article twice changes nothing", {
  html <- paste0(
    "<p id='top'>Go to <a href='#top'>top</a> or <a name='end'>end</a>.</p>",
    "<pre><code class='language-r hljs'>x &lt;- 1\n\ny</code></pre>",
    "<img src='https://example.com/a.png' alt='A &amp; B'>"
  )

  once <- sanitize_rendered_html(html)

  testthat::expect_identical(sanitize_rendered_html(once), once)
  testthat::expect_match(once, '<code class="language-r">', fixed = TRUE)
  testthat::expect_match(once, 'href="#user-content-top"', fixed = TRUE)
})

testthat::test_that("rendered links stay on the source site", {
  html <- xml2::read_html(as.character(render_document(list(
    source_url = "https://example.com/posts/story",
    markdown = "[Sign out](/logout) ![Chart](chart.png)"
  ))))

  testthat::expect_identical(
    xml2::xml_attr(xml2::xml_find_first(html, ".//a"), "href"),
    "https://example.com/logout"
  )
  testthat::expect_identical(
    xml2::xml_attr(xml2::xml_find_first(html, ".//img"), "src"),
    "https://example.com/posts/chart.png"
  )
})

testthat::test_that("article images load late and don't report the reader", {
  html <- xml2::read_html(sanitize_rendered_html(paste0(
    "<img src='https://example.com/a.png' alt='Chart' style='width:9999px'>",
    "<img src='https://tracker.example/open' width='1' height='1'>"
  )))

  testthat::expect_identical(
    lapply(xml2::xml_find_all(html, ".//img"), xml2::xml_attrs),
    list(c(
      src = "https://example.com/a.png",
      alt = "Chart",
      loading = "lazy",
      decoding = "async",
      referrerpolicy = "no-referrer"
    ))
  )
})

testthat::test_that("task lists show what is done", {
  html <- xml2::read_html(as.character(render_document(list(
    markdown = "- [x] Written\n- [ ] Edited"
  ))))

  testthat::expect_identical(
    trimws(gsub(
      "\\s+",
      " ",
      xml2::xml_text(xml2::xml_find_all(html, ".//li"))
    )),
    c("\u2611 Written", "\u2610 Edited")
  )
})

testthat::test_that("rendered documents restore safe video embeds", {
  document <- list(
    markdown = paste(
      "![](https://www.youtube.com/watch?v=18PIeJoxYtc)",
      "![Youtube video](https://i.ytimg.com/vi/U4xozqrcWdQ/hqdefault.jpg)",
      sep = "\n\n"
    )
  )

  html <- as.character(render_document(document))

  testthat::expect_length(
    gregexpr("<iframe", html, fixed = TRUE)[[1]],
    2L
  )
  testthat::expect_match(
    html,
    "https://www.youtube-nocookie.com/embed/18PIeJoxYtc",
    fixed = TRUE
  )
  testthat::expect_match(html, 'sandbox="allow-scripts', fixed = TRUE)
  testthat::expect_no_match(html, "<img", fixed = TRUE)
})

testthat::test_that("feed-copy video embeds survive the complete rendering pipeline", {
  entry <- as.list(sample_rill_data()$entries[1, , drop = FALSE])
  entry$url <- "https://example.com/posts/story/"
  entry$feed_content <- paste(
    "# Video notes",
    "![YouTube](https://i.ytimg.com/vi/U4xozqrcWdQ/hqdefault.jpg)",
    "<div><iframe src='https://player.vimeo.com/video/12345' onload='bad()'></iframe></div>",
    "<iframe src='https://attacker.example/embed/12345'></iframe>",
    "<iframe src='//www.youtube.com/embed/18PIeJoxYtc'></iframe>",
    "Read [the details](details).",
    sep = "\n\n"
  )

  document <- document_fallback(entry, reason = "feed-fallback")
  html <- xml2::read_html(as.character(render_document(document)))
  frames <- xml2::xml_find_all(html, ".//iframe")

  testthat::expect_identical(
    xml2::xml_attr(frames, "src"),
    c(
      "https://www.youtube-nocookie.com/embed/U4xozqrcWdQ",
      "https://player.vimeo.com/video/12345",
      "https://www.youtube-nocookie.com/embed/18PIeJoxYtc"
    )
  )
  testthat::expect_identical(
    xml2::xml_attr(frames, "sandbox"),
    rep("allow-scripts allow-same-origin allow-presentation", 3L)
  )
  testthat::expect_identical(
    xml2::xml_attr(frames, "onload"),
    rep(NA_character_, 3L)
  )
  testthat::expect_identical(
    xml2::xml_text(xml2::xml_find_first(html, ".//h1")),
    "Video notes"
  )
  testthat::expect_identical(
    xml2::xml_attr(xml2::xml_find_first(html, ".//a"), "href"),
    "https://example.com/posts/story/details"
  )
  testthat::expect_no_match(xml2::xml_text(html), "![](", fixed = TRUE)
})

testthat::test_that("the sanitizer permits only known video providers", {
  input <- paste0(
    "<iframe src='https://player.vimeo.com/video/12345' onload='bad()'></iframe>",
    "<iframe src='https://attacker.example/embed/12345'></iframe>"
  )

  html <- sanitize_rendered_html(input)

  testthat::expect_match(
    html,
    "https://player.vimeo.com/video/12345",
    fixed = TRUE
  )
  testthat::expect_no_match(html, "attacker.example", fixed = TRUE)
  testthat::expect_no_match(html, "onload", fixed = TRUE)
})

testthat::test_that("raw trusted video frames survive markdown tag filtering", {
  document <- list(
    markdown = paste0(
      "<iframe src='https://www.youtube.com/embed/18PIeJoxYtc'></iframe>",
      "<iframe src='https://attacker.example/embed/18PIeJoxYtc'></iframe>"
    )
  )

  html <- as.character(render_document(document))

  testthat::expect_match(
    html,
    "https://www.youtube-nocookie.com/embed/18PIeJoxYtc",
    fixed = TRUE
  )
  testthat::expect_no_match(html, "attacker.example", fixed = TRUE)
})
