testthat::test_that("summaries keep words apart and skip what pages hide", {
  html <- paste0(
    "<style>.lead { color: red }</style><script>track()</script>",
    "<h2>News</h2><p>One<br>two</p><ul><li>a</li><li>b</li></ul>",
    "<audio src='x.mp3'>Your browser can't play this.</audio>"
  )

  testthat::expect_identical(plain_summary(html), "News One two a b")
  testthat::expect_identical(plain_summary("<p> </p>"), NA_character_)
  testthat::expect_identical(plain_summary(NA_character_), NA_character_)
  testthat::expect_identical(
    plain_summary("<p>Several longer words</p>", max_chars = 17L),
    "Several longer\u2026"
  )
})

testthat::test_that("titles read as text", {
  titles <- c(
    "It&#8217;s AT&amp;T &mdash; <em>finally</em>",
    "Q&A: Vec<T> in <code>Rust</code>",
    "a < b",
    "  "
  )

  testthat::expect_identical(
    vapply(titles, title_text, character(1), USE.NAMES = FALSE),
    c(
      "It\u2019s AT&T \u2014 finally",
      "Q&A: Vec<T> in Rust",
      "a < b",
      NA_character_
    )
  )

  atom <- paste0(
    "<feed xmlns='http://www.w3.org/2005/Atom'>",
    "<title type='html'>R &amp;amp; D</title><entry><id>1</id>",
    "<title>The &lt;b&gt; tag</title></entry></feed>"
  )
  parsed <- parse_feed_document(atom, "https://blog.example/feed")
  testthat::expect_identical(parsed$feed$title, "R & D")
  testthat::expect_identical(parsed$entries$title, "The <b> tag")
})

testthat::test_that("untitled posts are named after their opening words", {
  opening <- \(words) opening_words(paste(words, collapse = " "))

  testthat::expect_identical(opening("Just a short note"), "Just a short note")
  testthat::expect_identical(
    opening(c("Rill now plays podcasts.", rep("More words", 20L))),
    "Rill now plays podcasts."
  )
  testthat::expect_identical(
    opening(rep("word", 40L)),
    paste0(paste(rep("word", 15L), collapse = " "), "\u2026")
  )

  rss <- paste0(
    "<rss><channel><title>Notes</title><item><guid>1</guid>",
    "<description>&lt;p&gt;Hello &amp;amp; hi&lt;/p&gt;</description></item>",
    "<item><link>https://notes.example/2</link></item></channel></rss>"
  )
  testthat::expect_identical(
    parse_feed_document(rss, "https://notes.example/feed")$entries$title,
    c("Hello & hi", "Untitled")
  )
})

testthat::test_that("an untitled post's summary goes on from its title", {
  post <- "Just landed in Berlin. The weather is lovely."
  testthat::expect_identical(opening_words(post), "Just landed in Berlin.")
  testthat::expect_identical(
    text_after_opening(post),
    "The weather is lovely."
  )
  testthat::expect_identical(text_after_opening("Good morning!"), NA_character_)
  testthat::expect_identical(text_after_opening(NA_character_), NA_character_)

  long <- paste(rep("word", 40L), collapse = " ")
  opening <- sub("\u2026$", "", opening_words(long))
  rest <- sub("^\u2026", "", text_after_opening(long))
  testthat::expect_identical(paste(opening, rest), long)
})

testthat::test_that("audio and video attached to a story play in its article", {
  article <- function(item) {
    rss <- paste0(
      "<rss xmlns:media='http://search.yahoo.com/mrss/'><channel>",
      "<title>Show</title><link>https://show.example</link><item>",
      "<title>Episode</title><link>https://show.example/1</link>",
      item,
      "</item></channel></rss>"
    )
    entry <- parse_feed_document(rss, "https://show.example/feed")$entries
    xml2::read_html(as.character(
      render_document(document_fallback(as.list(entry)))
    ))
  }
  player <- \(html) xml2::xml_attrs(xml2::xml_find_all(html, "//audio|//video"))

  audio <- article(paste0(
    "<description>Notes &amp; links:\n\nhttps://show.example/a.</description>",
    "<enclosure url='https://cdn.example/1.mp3?a=1&amp;b=2' type='audio/mpeg'/>"
  ))
  testthat::expect_identical(
    player(audio)[[1L]][c("controls", "src")],
    c(controls = "controls", src = "https://cdn.example/1.mp3?a=1&b=2")
  )
  testthat::expect_identical(
    trimws(xml2::xml_text(xml2::xml_find_all(audio, "//p"))),
    c("", "Notes & links:", "https://show.example/a.")
  )

  video <- article(paste0(
    "<media:content url='https://cdn.example/1.mp4' medium='video'/>",
    "<media:thumbnail url='https://cdn.example/1.jpg'/>"
  ))
  testthat::expect_identical(
    player(video)[[1L]][c("controls", "src", "poster")],
    c(
      controls = "controls",
      src = "https://cdn.example/1.mp4",
      poster = "https://cdn.example/1.jpg"
    )
  )

  written <- article(paste0(
    "<description>**Read** [the notes](/notes)\nand more</description>",
    "<enclosure url='https://cdn.example/1.mp3' type='audio/mpeg'/>"
  ))
  testthat::expect_length(player(written), 1L)
  testthat::expect_identical(
    xml2::xml_attr(xml2::xml_find_all(written, "//a"), "href"),
    "https://show.example/notes"
  )
  testthat::expect_length(xml2::xml_find_all(written, "//strong"), 1L)
  testthat::expect_length(xml2::xml_find_all(written, "//br"), 1L)

  # Many podcast sites already include a player in their notes.
  testthat::expect_length(
    player(article(paste0(
      "<description>&lt;audio controls src='https://cdn.example/1.mp3'&gt;",
      "&lt;/audio&gt;</description>",
      "<enclosure url='https://cdn.example/1.mp3' type='audio/mpeg'/>"
    ))),
    1L
  )
})

testthat::test_that("a story about one video plays it once", {
  videos <- function(content) {
    url <- "https://www.youtube.com/watch?v=abcdefghijk"
    html <- sanitize_rendered_html(content_with_player(content, NULL, url))
    sum(gregexpr("<iframe", html, fixed = TRUE)[[1L]] > 0L)
  }
  thumbnail <- "https://i.ytimg.com/vi/abcdefghijk/hqdefault.jpg"

  testthat::expect_identical(videos("Watch https://youtu.be/abcdefghijk"), 1L)
  testthat::expect_identical(
    videos("<iframe src='//www.youtube.com/embed/abcdefghijk'></iframe>"),
    1L
  )
  testthat::expect_identical(videos(sprintf("<img src='%s'>", thumbnail)), 1L)
})
