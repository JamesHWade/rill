testthat::test_that("link preview UI renders accessible card and modal shells", {
  html <- htmltools::renderTags(link_preview_ui())$html
  doc <- xml2::read_html(paste0("<div>", html, "</div>"))

  card <- xml2::xml_find_first(doc, "//aside[@id='rill-link-preview-card']")
  dialog <- xml2::xml_find_first(
    doc,
    "//dialog[@id='rill-link-preview-dialog']"
  )

  testthat::expect_identical(xml2::xml_attr(card, "aria-label"), "Link preview")
  testthat::expect_identical(xml2::xml_has_attr(card, "hidden"), TRUE)
  testthat::expect_identical(
    xml2::xml_attr(dialog, "aria-labelledby"),
    "link-preview-dialog-title"
  )

  external_links <- xml2::xml_find_all(doc, "//a[@target]")
  testthat::expect_all_equal(xml2::xml_attr(external_links, "target"), "_blank")
  testthat::expect_all_equal(
    xml2::xml_attr(external_links, "rel"),
    "noopener noreferrer"
  )
})

testthat::test_that("document_rendered_links keeps only sanitized HTTP(S) destinations", {
  document <- list(
    source_url = "https://blog.example/posts/start",
    markdown = paste(
      "[Relative](/guide) and [External](https://docs.example/a?x=1&y=2)",
      "[Duplicate](https://docs.example/a?x=1&y=2)",
      "[Section](#notes) [Mail](mailto:hi@example.com)",
      "[Bad](javascript:alert(1))"
    )
  )

  links <- document_rendered_links(document)

  testthat::expect_identical(
    links,
    c("https://blog.example/guide", "https://docs.example/a?x=1&y=2")
  )
})

testthat::test_that("preview destinations reject private addresses, credentials, and unusual ports", {
  testthat::local_mocked_bindings(resolve_host = function(host) {
    switch(
      host,
      "public.example" = "93.184.216.34",
      "mixed.example" = c("93.184.216.34", "10.0.0.1"),
      "127.0.0.1"
    )
  })

  dest <- link_preview_destination("https://public.example/article")
  testthat::expect_identical(dest$resolve, "public.example:443:93.184.216.34")
  testthat::expect_error(
    link_preview_destination("https://public.example:8443/article"),
    class = "rill_port_refused"
  )
  testthat::expect_null(link_preview_destination("http://127.0.0.1:8443/"))
  testthat::expect_null(link_preview_destination(
    "https://user:pass@public.example/article"
  ))
  testthat::expect_null(link_preview_destination(
    "https://mixed.example/article"
  ))
  testthat::expect_null(link_preview_destination("http://127.0.0.1/secret"))
  testthat::expect_null(link_preview_destination("http://169.254.169.254/meta"))
  testthat::expect_null(link_preview_destination("https://[::1]/secret"))
})

testthat::test_that("every link preview redirect is rechecked against DNS rebinding", {
  resolutions <- 0L
  downloads <- 0L
  testthat::local_mocked_bindings(
    resolve_host = function(host) {
      resolutions <<- resolutions + 1L
      if (resolutions == 1L) "93.184.216.34" else "127.0.0.1"
    },
    link_preview_download = function(destination, mode = "card") {
      downloads <<- downloads + 1L
      list(
        status_code = 302L,
        headers = list(location = "/internal"),
        content_type = "text/html",
        content = raw(),
        truncated = FALSE,
        too_large = FALSE
      )
    }
  )

  testthat::expect_error(
    link_preview_fetch_raw("https://public.example/start", mode = "card"),
    class = "rill_url_invalid"
  )
  testthat::expect_identical(downloads, 1L)
  testthat::expect_identical(resolutions, 2L)
})

testthat::test_that("link preview streaming truncates large cards and stops binary files early", {
  pdf_headers <- charToRaw(
    "HTTP/1.1 200 OK\r\nContent-Type: application/pdf\r\n\r\n"
  )
  chunks_read <- 0L
  testthat::local_mocked_bindings(
    link_preview_handle_data = function(handle) {
      list(status_code = 200L, type = "application/pdf", headers = pdf_headers)
    },
    link_preview_stream = function(url, callback, handle) {
      chunks_read <<- chunks_read + 1L
      callback(charToRaw("%PDF-1.7"))
      stop("Stream must stop after detecting PDF")
    }
  )

  pdf <- link_preview_download(
    list(
      url = "https://docs.example/paper.pdf",
      resolve = "docs.example:443:93.184.216.34"
    ),
    mode = "card"
  )
  testthat::expect_identical(pdf$status_code, 200L)
  testthat::expect_identical(pdf$truncated, TRUE)
  testthat::expect_length(pdf$content, 0L)
  testthat::expect_identical(chunks_read, 1L)

  html_headers <- charToRaw(
    "HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=utf-8\r\n\r\n"
  )
  head_chunk <- charToRaw(paste0(
    "<html><head><title>Long Page</title>",
    "<meta name='description' content='Kept from the head.'></head><body>"
  ))
  big_chunk <- charToRaw(strrep("a", link_preview_card_max_bytes))
  testthat::local_mocked_bindings(
    link_preview_handle_data = function(handle) {
      list(status_code = 200L, type = "text/html", headers = html_headers)
    },
    link_preview_stream = function(url, callback, handle) {
      callback(head_chunk)
      callback(big_chunk)
      stop("Stream must stop at card byte limit")
    }
  )

  truncated <- link_preview_download(
    list(
      url = "https://docs.example/long",
      resolve = "docs.example:443:93.184.216.34"
    ),
    mode = "card"
  )
  testthat::expect_identical(truncated$truncated, TRUE)
  testthat::expect_identical(
    length(truncated$content),
    link_preview_card_max_bytes
  )
  meta <- link_preview_extract_meta(
    read_markup(
      decode_markup(truncated$content, truncated$content_type),
      as_html = TRUE
    ),
    "https://docs.example/long"
  )
  testthat::expect_identical(meta$title, "Long Page")
  testthat::expect_identical(meta$description, "Kept from the head.")

  # Splitting a multibyte UTF-8 sequence at the truncation boundary still decodes cleanly.
  split_utf8 <- c(charToRaw("<p>Caf"), as.raw(c(0xC3L, 0xA9L, 0xE2L, 0x80L)))
  trimmed <- link_preview_trim_truncated_bytes(split_utf8, truncated = TRUE)
  testthat::expect_identical(
    decode_markup(trimmed, "text/html"),
    "<p>Caf\u00e9"
  )
})

testthat::test_that("HTML metadata extraction reads OpenGraph, JSON-LD, and opening paragraphs", {
  html_og <- paste0(
    "<html><head>",
    "<title>Deep Rivers - Example Press</title>",
    "<meta property='og:site_name' content='Example Press'>",
    "<meta property='og:description' content='How rivers carve valleys over time.'>",
    "<meta name='author' content='Ada Lovelace'>",
    "<meta property='article:published_time' content='2026-06-15T12:00:00Z'>",
    "</head><body><p>Body text.</p></body></html>"
  )
  meta_og <- link_preview_extract_meta(
    read_markup(html_og, as_html = TRUE),
    "https://www.example.com/rivers"
  )
  testthat::expect_identical(meta_og$site, "Example Press")
  testthat::expect_identical(meta_og$title, "Deep Rivers")
  testthat::expect_identical(
    meta_og$description,
    "How rivers carve valleys over time."
  )
  testthat::expect_identical(meta_og$author, "Ada Lovelace")
  testthat::expect_match(meta_og$published, "2026|Jun")

  # Hyphenated titles must not be chopped by a bare word match.
  testthat::expect_identical(
    link_preview_strip_site_suffix("My R-Blog", "Blog"),
    "My R-Blog"
  )

  html_ld <- paste0(
    "<html><head><title>Plain Title</title>",
    "<script type='application/ld+json'>",
    '{"@graph":[{"headline":"Structured Essay","author":{"name":"Grace Hopper"},',
    '"publisher":{"name":"Field Notes"},"datePublished":"2026-04-01T00:00:00Z"}]}',
    "</script></head><body>",
    "<nav><p>Navigation crumb that is long enough to look like a real sentence.</p></nav>",
    "<main><p>Short.</p><p>This opening paragraph gives the reader the real context ",
    "of the essay without needing a separate meta tag.</p></main></body></html>"
  )
  meta_ld <- link_preview_extract_meta(
    read_markup(html_ld, as_html = TRUE),
    "https://notes.example/essay"
  )
  testthat::expect_identical(meta_ld$site, "Field Notes")
  testthat::expect_identical(meta_ld$title, "Structured Essay")
  testthat::expect_identical(meta_ld$author, "Grace Hopper")
  testthat::expect_match(
    meta_ld$description,
    "This opening paragraph gives the reader",
    fixed = TRUE
  )
})

testthat::test_that("modal extraction sanitizes markup, isolates IDs, and handles special types", {
  article_html <- paste0(
    "<html><head><title>Clean Essay | Journal</title>",
    "<meta property='og:site_name' content='Journal'></head><body>",
    "<nav><a href='/home'>Home</a></nav>",
    "<article><h2 id='intro'>Introduction</h2>",
    "<p onclick='alert(1)'>",
    paste(rep("Readable prose about rivers and streams.", 10L), collapse = " "),
    " See <a href='#intro'>above</a> and <a href='/more'>more</a>.</p>",
    "<script>alert(2)</script></article></body></html>"
  )
  testthat::local_mocked_bindings(
    link_preview_defuddle_html = function(...) NULL
  )
  res <- link_preview_build_from_response(
    list(
      status_code = 200L,
      headers = list(),
      content_type = "text/html; charset=utf-8",
      content = charToRaw(article_html),
      truncated = FALSE,
      too_large = FALSE,
      url = "https://journal.example/posts/rivers"
    ),
    "https://journal.example/posts/rivers#intro",
    mode = "modal",
    config = list(defuddle_backend = "local")
  )

  testthat::expect_identical(res$payload$ok, TRUE)
  testthat::expect_identical(res$payload$kind, "article")
  testthat::expect_identical(res$payload$title, "Clean Essay")
  testthat::expect_identical(res$payload$fragment, "intro")
  testthat::expect_match(
    res$payload$html,
    'id="preview-content-intro"',
    fixed = TRUE
  )
  testthat::expect_match(
    res$payload$html,
    'href="#preview-content-intro"',
    fixed = TRUE
  )
  testthat::expect_match(
    res$payload$html,
    'href="https://journal.example/more"',
    fixed = TRUE
  )
  testthat::expect_no_match(
    res$payload$html,
    "user-content-|onclick|<script|<nav"
  )

  # Interstitial bot checks become an honest fallback instead of showing junk.
  blocked_html <- paste0(
    "<html><head><title>Just a moment...</title></head><body>",
    "<main><p>Checking your browser before accessing this site. ",
    "Please enable JavaScript and cookies to continue verifying you are not a robot.</p>",
    "</main></body></html>"
  )
  blocked <- link_preview_build_from_response(
    list(
      status_code = 200L,
      headers = list(),
      content_type = "text/html",
      content = charToRaw(blocked_html),
      truncated = FALSE,
      too_large = FALSE,
      url = "https://gated.example/story"
    ),
    "https://gated.example/story",
    mode = "modal",
    config = list(defuddle_backend = "local")
  )
  testthat::expect_identical(blocked$payload$kind, "page")
  testthat::expect_null(blocked$payload$html)
  testthat::expect_match(blocked$payload$note, "couldn't extract", fixed = TRUE)

  # YouTube links embed privacy-enhanced players cleanly.
  video <- link_preview_build_from_response(
    list(
      status_code = 200L,
      headers = list(),
      content_type = "text/html",
      content = charToRaw(
        "<html><head><title>River Talk - YouTube</title><meta property='og:site_name' content='YouTube'></head><body></body></html>"
      ),
      truncated = FALSE,
      too_large = FALSE,
      url = "https://www.youtube.com/watch?v=18PIeJoxYtc"
    ),
    "https://youtu.be/18PIeJoxYtc",
    mode = "modal",
    config = list(defuddle_backend = "local")
  )
  testthat::expect_identical(video$payload$kind, "video")
  testthat::expect_identical(video$payload$title, "River Talk")
  testthat::expect_identical(video$payload$note, "YouTube video")
  testthat::expect_match(video$payload$provenance, "YouTube", fixed = TRUE)
  testthat::expect_match(
    video$payload$html,
    "https://www.youtube-nocookie.com/embed/18PIeJoxYtc",
    fixed = TRUE
  )

  # Even when metadata fetch fails, YouTube links keep YouTube provenance.
  yt_fallback <- link_preview_video_payload(
    "https://youtu.be/18PIeJoxYtc",
    "https://youtu.be/18PIeJoxYtc",
    mode = "card",
    embed_url = "https://www.youtube-nocookie.com/embed/18PIeJoxYtc"
  )
  testthat::expect_identical(yt_fallback$site, "YouTube")
  testthat::expect_identical(yt_fallback$title, "YouTube video")
  testthat::expect_identical(yt_fallback$note, "YouTube video")
  testthat::expect_match(yt_fallback$provenance, "YouTube", fixed = TRUE)

  # Verified raster images render; SVGs are refused safely.
  png <- c(as.raw(c(137, 80, 78, 71, 13, 10, 26, 10)), raw(20L))
  img <- link_preview_build_from_response(
    list(
      status_code = 200L,
      headers = list(),
      content_type = "image/png",
      content = png,
      truncated = FALSE,
      too_large = FALSE,
      url = "https://cdn.example/diagram.png"
    ),
    "https://cdn.example/diagram.png",
    mode = "modal",
    config = list(defuddle_backend = "local")
  )
  testthat::expect_identical(img$payload$kind, "image")
  testthat::expect_match(
    img$payload$html,
    "data:image/png;base64,",
    fixed = TRUE
  )

  svg <- link_preview_build_from_response(
    list(
      status_code = 200L,
      headers = list(),
      content_type = "image/svg+xml",
      content = charToRaw("<svg><script>alert(1)</script></svg>"),
      truncated = FALSE,
      too_large = FALSE,
      url = "https://cdn.example/icon.svg"
    ),
    "https://cdn.example/icon.svg",
    mode = "modal",
    config = list(defuddle_backend = "local")
  )
  testthat::expect_null(svg$payload$html)
  testthat::expect_match(
    svg$payload$note,
    "can't be previewed safely",
    fixed = TRUE
  )

  # PDFs and HTTP 403 produce clear, calm notes.
  pdf <- link_preview_build_from_response(
    list(
      status_code = 200L,
      headers = list(),
      content_type = "application/pdf",
      content = raw(),
      truncated = TRUE,
      too_large = FALSE,
      url = "https://papers.example/study.pdf"
    ),
    "https://papers.example/study.pdf",
    mode = "card",
    config = list(defuddle_backend = "local")
  )
  testthat::expect_identical(pdf$payload$kind, "file")
  testthat::expect_identical(pdf$payload$can_peek, FALSE)
  testthat::expect_match(pdf$payload$note, "PDF document", fixed = TRUE)

  denied <- link_preview_build_from_response(
    list(
      status_code = 403L,
      headers = list(),
      content_type = "text/html",
      content = raw(),
      truncated = FALSE,
      too_large = FALSE,
      url = "https://paywall.example/story"
    ),
    "https://paywall.example/story",
    mode = "card",
    config = list(defuddle_backend = "local")
  )
  testthat::expect_identical(denied$payload$ok, FALSE)
  testthat::expect_match(denied$payload$note, "requires opening", fixed = TRUE)
})

testthat::test_that("reused cached HTML preserves non-UTF-8 characters as UTF-8", {
  win1252_html <- iconv(
    paste0(
      "<html><head><title>Caf\u00e9 Notes</title></head><body><article><p>",
      paste(
        rep("Freshly brewed Caf\u00e9 prose for readers.", 8L),
        collapse = " "
      ),
      "</p></article></body></html>"
    ),
    from = "UTF-8",
    to = "windows-1252",
    toRaw = TRUE
  )[[1L]]

  testthat::local_mocked_bindings(
    link_preview_fetch_raw = function(url, mode = "card") {
      list(
        status_code = 200L,
        headers = list(),
        content_type = "text/html; charset=windows-1252",
        content = win1252_html,
        truncated = FALSE,
        too_large = FALSE,
        url = url
      )
    },
    link_preview_defuddle_html = function(...) NULL
  )

  card <- link_preview_fetch_external(
    "https://cafe.example/post",
    mode = "card"
  )
  testthat::expect_identical(card$payload$title, "Caf\u00e9 Notes")
  testthat::expect_false(is.null(card$cached_page))

  modal <- link_preview_fetch_external(
    "https://cafe.example/post",
    mode = "modal",
    cached_page = card$cached_page
  )
  testthat::expect_identical(modal$payload$title, "Caf\u00e9 Notes")
  testthat::expect_match(modal$payload$html, "Caf\u00e9 prose", fixed = TRUE)
  testthat::expect_no_match(modal$payload$html, "Caf\u00c3", fixed = TRUE)
})

testthat::test_that("a preview keeps the text on screen for the Library", {
  page <- function(content, type = "text/html", truncated = FALSE) {
    link_preview_build_from_response(
      list(
        status_code = 200L,
        headers = list(),
        content_type = type,
        content = charToRaw(content),
        truncated = truncated,
        too_large = FALSE,
        url = "https://journal.example/posts/rivers",
        fetched_at = "2026-12-30T09:00:00Z"
      ),
      "https://short.example/r",
      mode = "modal",
      config = list(defuddle_backend = "local")
    )
  }
  html <- paste0(
    "<html><head><title>Rivers | Journal</title>",
    "<meta property='og:site_name' content='Journal'>",
    "<meta property='article:published_time' content='2026-12-01T08:00:00Z'>",
    "</head><body><nav>Home</nav><article><h2 id='intro'>Introduction</h2><p>",
    paste(rep("Readable prose about rivers and streams.", 10L), collapse = " "),
    " <a href='/more'>More</a>.</p></article></body></html>"
  )
  testthat::local_mocked_bindings(
    link_preview_defuddle_html = function(...) NULL
  )

  result <- page(html)
  copy <- result$copy
  rendered <- preview_render_document(list(
    markdown = copy$markdown,
    source_url = copy$url
  ))

  testthat::expect_identical(copy$url, "https://journal.example/posts/rivers")
  testthat::expect_identical(copy$title, "Rivers")
  testthat::expect_identical(copy$published_at, "2026-12-01T08:00:00Z")
  testthat::expect_identical(copy$captured_at, "2026-12-30T09:00:00Z")
  testthat::expect_identical(
    readable_text(rendered),
    readable_text(result$payload$html)
  )
  testthat::expect_match(
    rendered,
    'href="https://journal.example/more"',
    fixed = TRUE
  )

  testthat::expect_identical(
    page("# Notes\n\nPlain words.", "text/markdown")$copy$markdown,
    "# Notes\n\nPlain words."
  )
  testthat::expect_match(
    as.character(render_document(page("a < b", "text/plain")$copy)),
    "<code>a &lt; b</code>",
    fixed = TRUE
  )
  video <- link_preview_build_from_response(
    list(
      status_code = 200L,
      content_type = "text/html",
      content = charToRaw("<html><head><title>Otters</title></head></html>"),
      url = "https://www.youtube.com/watch?v=dQw4w9WgXcQ"
    ),
    "https://www.youtube.com/watch?v=dQw4w9WgXcQ",
    mode = "modal",
    config = list()
  )
  testthat::expect_identical(video$copy$title, "Otters")
  testthat::expect_match(
    as.character(render_document(video$copy)),
    "youtube-nocookie.com/embed/dQw4w9WgXcQ",
    fixed = TRUE
  )
  testthat::expect_null(page(html, truncated = TRUE)$copy)
  testthat::expect_null(page("Plain words.", "text/plain", TRUE)$copy)

  testthat::local_mocked_bindings(
    link_preview_defuddle_html = function(...) {
      list(
        html = "<p>Extracted.</p>",
        word_count = 1L,
        metadata = list(author = "Ada Lovelace"),
        markdown = "Extracted.",
        producer = "defuddle-local",
        producer_version = "1.0.0"
      )
    }
  )
  copy <- page(html)$copy
  testthat::expect_identical(copy$markdown, "Extracted.")
  testthat::expect_identical(copy$author, "Ada Lovelace")
  testthat::expect_identical(copy$producer, "defuddle-local")
})

testthat::test_that("adding a previewed page makes a private Capture to highlight", {
  store <- rill_store(list(demo_mode = TRUE))
  link <- "https://short.example/r#top"
  copy <- link_preview_copy(
    list(
      url = "https://journal.example/posts/rivers",
      title = "Rivers",
      author = NULL,
      site = "Journal"
    ),
    "The river *turns* twice.\n\n[More](../more)",
    captured_at = "2026-12-30T09:00:00Z",
    published_at = "2026-12-01T08:00:00Z",
    producer = "defuddle-local"
  )

  testthat::expect_null(link_preview_add(store, "reader", link, NULL, "from"))
  added <- link_preview_add(store, "reader", link, copy, "from")
  document <- store_get_document(store, "reader", added$entry_id)

  testthat::expect_identical(added$created, TRUE)
  testthat::expect_identical(document$document_id, added$document_id)
  testthat::expect_identical(document$acquisition_method, "link_capture")
  testthat::expect_identical(document$reader_id, "reader")
  testthat::expect_identical(document$captured_at, "2026-12-30 09:00:00 UTC")
  testthat::expect_identical(
    document$provenance$producer_metadata$linked_from_document_id,
    "from"
  )
  testthat::expect_match(
    as.character(render_document(document)),
    'href="https://journal.example/more"',
    fixed = TRUE
  )
  testthat::expect_in(
    added$entry_id,
    store_list_entries(store, "reader", "unread")$entry_id
  )

  # Both addresses lead to it, and a second try changes nothing.
  for (address in c(link, "https://journal.example/posts/rivers/")) {
    testthat::expect_identical(
      link_preview_find_library_entry(store, "reader", address)$entry_id,
      added$entry_id
    )
  }
  testthat::expect_identical(
    link_preview_add(store, "reader", link, NULL, "from"),
    list(entry_id = added$entry_id, created = FALSE)
  )
  testthat::expect_identical(
    link_preview_from_library(
      store,
      "reader",
      store_get_entry(store, "reader", added$entry_id)
    )$site,
    "Journal"
  )

  highlight_save(
    store,
    "reader",
    "highlight-1",
    added$document_id,
    "The river turns twice."
  )
  testthat::expect_identical(
    highlight_get(store, "reader", "highlight-1")$passage,
    "The river turns twice."
  )

  store_ensure_reader(store, "other-reader")
  testthat::expect_null(
    store_get_document_by_id(store, "other-reader", added$document_id)
  )
})

testthat::test_that("adding a page leaves a story that's in the Library alone", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  entry <- store_get_entry(store, "reader", "sample-entry-1")
  before <- store_get_document(store, "reader", entry$entry_id)
  copy <- link_preview_copy(
    list(url = entry$url, title = "Another copy", site = "Rill"),
    "Other words."
  )

  added <- link_preview_add(
    store,
    "reader",
    "https://short.example/welcome",
    copy,
    "from"
  )

  testthat::expect_identical(added$entry_id, entry$entry_id)
  testthat::expect_identical(added$created, FALSE)
  testthat::expect_identical(
    store_get_document(store, "reader", entry$entry_id)$document_id,
    before$document_id
  )
})

testthat::test_that("exited preview workers that throw return a terminal failure result", {
  testthat::local_mocked_bindings(
    link_preview_launch_worker = function(...) {
      list(
        is_alive = function() FALSE,
        get_result = function() stop("worker crashed"),
        kill = function() invisible(NULL)
      )
    }
  )

  job <- link_preview_fetch_async(
    "https://docs.example/post",
    mode = "card",
    config = list(defuddle_backend = "local")
  )
  result <- job$poll()
  testthat::expect_type(result, "list")
  testthat::expect_null(result$payload)
})

testthat::test_that("link preview server enforces authorization, caches results, and serves Library links locally", {
  config <- rill_config()
  config$demo_mode <- TRUE
  config$actor_id <- "reader-a"
  store <- rill_store(config)

  # Story 5 links to hosting.Rmd; add a second story linking to story 1 in the Library.
  doc5 <- store_get_document(store, "reader-a", "sample-entry-5")
  doc1 <- store_get_document(store, "reader-a", "sample-entry-1")
  entry1 <- store_get_entry(store, "reader-a", "sample-entry-1")
  linked_doc <- new_rill_document(
    entry_id = "sample-entry-2",
    source_url = "https://github.com/JamesHWade/rill#features",
    markdown = paste0(
      "See [Welcome](",
      entry1$url,
      "#top) and [External](https://docs.example/post)."
    ),
    acquisition_method = "sample",
    producer = "rill",
    title = "Story with links"
  )
  store_save_document(store, linked_doc)
  store$memory$document_heads[["sample-entry-2"]] <- linked_doc$document_id

  messages <- list()
  fetch_calls <- list()
  cancelled <- 0L

  fake_fetch <- function(url, mode, config, cached_page = NULL) {
    fetch_calls[[length(fetch_calls) + 1L]] <<- list(
      url = url,
      mode = mode,
      has_cached_page = !is.null(cached_page)
    )
    list(
      poll = function() {
        list(
          payload = link_preview_base_payload(
            url = url,
            original_url = url,
            mode = mode,
            site = "Docs",
            title = "External Post",
            description = "Summary from external page.",
            kind = "article",
            html = if (identical(mode, "modal")) {
              "<p>Full preview.</p>"
            } else {
              NULL
            }
          ),
          cached_page = if (identical(mode, "card")) {
            list(
              html = "<html><body><p>Cached HTML</p></body></html>",
              url = url,
              content_type = "text/html",
              status_code = 200L,
              truncated = FALSE
            )
          }
        )
      },
      cancel = function() {
        cancelled <<- cancelled + 1L
      }
    )
  }

  server <- function(input, output, session) {
    orig_send <- session$sendCustomMessage
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "rill-link-preview")) {
        messages[[length(messages) + 1L]] <<- message
      }
      orig_send(type, message)
    }
    controller <- link_preview_server(
      input,
      session,
      config,
      store,
      "reader-a",
      fetch = fake_fetch
    )
    session$onSessionEnded(controller$close)
  }

  shiny::testServer(server, {
    session$flushReact()

    # 1. Arbitrary URL not in the Document is rejected without calling fetch.
    session$setInputs(
      link_preview_request = list(
        request_id = "req-unauth",
        mode = "card",
        source = "article",
        document_id = doc5$document_id,
        url = "https://arbitrary.example/secret"
      )
    )
    testthat::expect_length(fetch_calls, 0L)
    testthat::expect_identical(messages[[1L]]$unauthorized, TRUE)

    # 2. Link to a story already in the Reader's Library resolves locally (0 fetches).
    session$setInputs(
      link_preview_request = list(
        request_id = "req-lib",
        mode = "modal",
        source = "article",
        document_id = linked_doc$document_id,
        url = paste0(entry1$url, "#top")
      )
    )
    testthat::expect_length(fetch_calls, 0L)
    lib_msg <- messages[[2L]]
    testthat::expect_identical(lib_msg$in_library, TRUE)
    testthat::expect_identical(lib_msg$entry_id, "sample-entry-1")
    testthat::expect_identical(lib_msg$fragment, "top")
    testthat::expect_match(lib_msg$html, "Rill is a feed reader", fixed = TRUE)

    # 3. Newsletter link resolves locally from the Library (0 fetches).
    session$setInputs(
      link_preview_request = list(
        request_id = "req-news",
        mode = "card",
        source = "newsletter",
        entry_id = "sample-entry-1",
        document_id = doc1$document_id,
        url = entry1$url
      )
    )
    testthat::expect_length(fetch_calls, 0L)
    testthat::expect_identical(messages[[3L]]$in_library, TRUE)
    testthat::expect_identical(messages[[3L]]$title, "Welcome to Rill")

    # 4. External link fetches once for card, caches on repeat, and passes cached_page to modal.
    session$setInputs(
      link_preview_request = list(
        request_id = "req-card-1",
        mode = "card",
        source = "article",
        document_id = linked_doc$document_id,
        url = "https://docs.example/post"
      )
    )
    testthat::expect_length(fetch_calls, 1L)
    testthat::expect_identical(messages[[4L]]$title, "External Post")

    session$setInputs(
      link_preview_request = list(
        request_id = "req-card-2",
        mode = "card",
        source = "article",
        document_id = linked_doc$document_id,
        url = "https://docs.example/post"
      )
    )
    testthat::expect_length(fetch_calls, 1L)
    testthat::expect_identical(messages[[5L]]$request_id, "req-card-2")

    session$setInputs(
      link_preview_request = list(
        request_id = "req-modal-1",
        mode = "modal",
        source = "article",
        document_id = linked_doc$document_id,
        url = "https://docs.example/post"
      )
    )
    testthat::expect_length(fetch_calls, 2L)
    testthat::expect_identical(fetch_calls[[2L]]$mode, "modal")
    testthat::expect_identical(fetch_calls[[2L]]$has_cached_page, TRUE)
    testthat::expect_identical(messages[[6L]]$html, "<p>Full preview.</p>")

    # Repeat modal uses modal cache without fetching again.
    session$setInputs(
      link_preview_request = list(
        request_id = "req-modal-2",
        mode = "modal",
        source = "article",
        document_id = linked_doc$document_id,
        url = "https://docs.example/post"
      )
    )
    testthat::expect_length(fetch_calls, 2L)
    testthat::expect_identical(messages[[7L]]$request_id, "req-modal-2")
  })

  # Cancellation stops an in-flight worker on cancel input or session close.
  cancel_count <- 0L
  pending_fetch <- function(url, mode, config, cached_page = NULL) {
    list(
      poll = function() NULL,
      cancel = function() {
        cancel_count <<- cancel_count + 1L
      }
    )
  }
  later::with_temp_loop(shiny::testServer(
    function(input, output, session) {
      session$sendCustomMessage <- function(type, message) NULL
      controller <- link_preview_server(
        input,
        session,
        config,
        store,
        "reader-a",
        fetch = pending_fetch
      )
      session$onSessionEnded(controller$close)
    },
    {
      session$flushReact()
      session$setInputs(
        link_preview_request = list(
          request_id = "req-slow",
          mode = "card",
          source = "article",
          document_id = linked_doc$document_id,
          url = "https://docs.example/post"
        )
      )
      session$setInputs(link_preview_cancel = list(mode = "card", nonce = 1))
      testthat::expect_identical(cancel_count, 1L)
    }
  ))

  # Another Reader cannot preview links from reader-a's private capture.
  other_allowed <- new.env(parent = emptyenv())
  testthat::expect_null(link_preview_authorize_request(
    store,
    "reader-b",
    list(
      request_id = "req-cross",
      mode = "card",
      source = "article",
      document_id = linked_doc$document_id,
      url = "https://docs.example/post"
    ),
    other_allowed
  ))
})

testthat::test_that("a page is added from its preview without fetching it again", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  story <- new_rill_document(
    entry_id = "sample-entry-2",
    source_url = "https://github.com/JamesHWade/rill",
    markdown = "See [this](https://docs.example/post).",
    acquisition_method = "sample",
    producer = "rill"
  )
  store_save_document(store, story)
  messages <- list()
  added <- character()
  fetched <- 0L
  fetch <- function(url, mode, config, cached_page = NULL) {
    fetched <<- fetched + 1L
    payload <- link_preview_base_payload(
      url = url,
      original_url = url,
      mode = mode,
      title = "Post",
      html = "<p>Full preview.</p>"
    )
    list(
      poll = \() {
        list(
          payload = payload,
          copy = link_preview_copy(payload, "Full preview.")
        )
      },
      cancel = \() NULL
    )
  }
  server <- function(input, output, session) {
    session$sendCustomMessage <- function(type, message) {
      messages[[message$request_id]] <<- message
    }
    link_preview_server(
      input,
      session,
      list(),
      store,
      "reader",
      fetch = fetch,
      on_added = \(entry_id) added <<- c(added, entry_id)
    )
  }

  shiny::testServer(server, {
    session$flushReact()
    ask <- function(id, input = "link_preview_add", url = "post") {
      request <- list(
        request_id = id,
        mode = "modal",
        source = "article",
        document_id = story$document_id,
        url = paste0("https://docs.example/", url)
      )
      do.call(session$setInputs, stats::setNames(list(request), input))
      messages[[id]]
    }

    testthat::expect_identical(ask("too-soon")$expired, TRUE)
    shown <- ask("preview", "link_preview_request")
    testthat::expect_identical(shown$can_add, TRUE)
    testthat::expect_disjoint(c("copy", "markdown"), names(shown))
    testthat::expect_identical(
      ask("not-in-story", url = "secret")$unauthorized,
      TRUE
    )
    testthat::expect_length(added, 0L)

    result <- ask("add")
    testthat::expect_identical(result$in_library, TRUE)
    testthat::expect_identical(result$entry_id, added)
    testthat::expect_identical(
      store_get_document(store, "reader", added)$markdown,
      "Full preview."
    )

    testthat::expect_identical(ask("add-again")$entry_id, added)
    testthat::expect_length(added, 1L)
    testthat::expect_identical(
      ask("preview-again", "link_preview_request")$in_library,
      TRUE
    )
    testthat::expect_identical(fetched, 1L)
  })
})

testthat::test_that("link preview browser behavior handles hover, footnotes, modals, and modifiers", {
  node <- Sys.which("node")
  testthat::skip_if(
    !nzchar(node),
    "Node.js is required for browser logic tests"
  )
  log <- withr::local_tempfile()

  status <- system2(
    node,
    shQuote(c(
      testthat::test_path("fixtures", "link-preview.cjs"),
      rill_package_file("app", "www", "link-preview.js")
    )),
    stdout = log,
    stderr = log
  )

  testthat::expect_identical(
    status,
    0L,
    info = paste(readLines(log, warn = FALSE), collapse = "\n")
  )
})
