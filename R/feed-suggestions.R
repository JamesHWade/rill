# Suggests sites to follow from the links in stories a Reader opened. A link says
# that a writer they read thought a page was worth sending them to, which is a
# reason Rill can show. It contacts a site only when the Reader asks it to.
feed_suggestion_window <- 180
feed_suggestion_stories <- 200L

# A link here is to a page, a product, or a profile rather than a publication.
unfollowable_sites <- c(
  "amazon.com",
  "amzn.to",
  "apple.com",
  "archive.is",
  "archive.org",
  "archive.ph",
  "arxiv.org",
  "cran.r-project.org",
  "bit.ly",
  "bsky.app",
  "discord.com",
  "discord.gg",
  "doi.org",
  "eventbrite.com",
  "facebook.com",
  "github.com",
  "gitlab.com",
  "goodreads.com",
  "google.com",
  "imdb.com",
  "instagram.com",
  "linkedin.com",
  "link.mail.beehiiv.com",
  "list-manage.com",
  "mailchi.mp",
  "mastodon.social",
  "meetup.com",
  "npmjs.com",
  "patreon.com",
  "pinterest.com",
  "pypi.org",
  "reddit.com",
  "spotify.com",
  "t.co",
  "threads.net",
  "tiktok.com",
  "twitter.com",
  "vimeo.com",
  "wikimedia.org",
  "wikipedia.org",
  "x.com",
  "youtu.be",
  "youtube.com",
  "zoom.us"
)
# Each writer here has their own subdomain, so only the shared front page is out.
shared_hosts <- c(
  "beehiiv.com",
  "blogspot.com",
  "ghost.io",
  "medium.com",
  "substack.com",
  "tumblr.com",
  "wordpress.com",
  "ycombinator.com"
)

# What usually names a page after the "?". Anything else there is as likely to
# say where the link was, so a sponsor's link would look new in every story.
page_parameters <- c(
  "article",
  "article_id",
  "articleid",
  "id",
  "item",
  "nid",
  "p",
  "page_id",
  "post",
  "post_id",
  "story",
  "story_id",
  "storyid"
)

site_host <- function(urls) {
  hosts <- sub("^https?://([^/?#]*).*$", "\\1", tolower(trimws(urls)))
  hosts[!grepl("^https?://", tolower(trimws(urls)))] <- NA_character_
  hosts <- sub(":[0-9]+$", "", sub("^.*@", "", hosts))
  hosts <- sub("[.]$", "", sub("^www[.]", "", hosts))
  hosts[!grepl("^[a-z0-9-]+([.][a-z0-9-]+)+$", hosts)] <- NA_character_
  hosts
}

# The path of each link, and the page it goes to.
link_pages <- function(urls) {
  urls <- gsub("&(amp|#0*38);", "&", urls, ignore.case = TRUE)
  urls <- sub("#.*$", "", urls)
  path <- sub(
    "^https?://[^/]*",
    "",
    sub("[?].*$", "", urls),
    ignore.case = TRUE
  )
  path <- sub("/+$", "", path)
  query <- character(length(urls))
  asks <- grepl("?", urls, fixed = TRUE)
  query[asks] <- vapply(
    strsplit(sub("^[^?]*[?]", "", urls[asks]), "&", fixed = TRUE),
    function(parts) {
      named <- tolower(sub("=.*$", "", parts)) %in% page_parameters
      paste(sort(unique(parts[named])), collapse = "&")
    },
    character(1)
  )
  data.frame(path = path, page = paste0(path, "?", query, recycle0 = TRUE))
}

# Whether each host is one of `sites`, or belongs to the same site as one.
same_site <- function(hosts, sites) {
  sites <- unique(sites[!is.na(sites)])
  vapply(
    hosts,
    function(host) {
      host %in%
        sites ||
        any(endsWith(host, paste0(".", sites))) ||
        any(endsWith(sites, paste0(".", host)))
    },
    logical(1),
    USE.NAMES = FALSE
  )
}

# A Markdown link, or one in a reading copy that keeps its Feed's HTML.
document_link_pattern <- paste0(
  "(?:\\]\\(|<a [^>]*href=\")",
  "(https?://[^[:space:])\"]+)"
)

# One row for each link in the stories a Reader opened, starred, or saved.
store_opened_links <- function(store, reader_id, now = Sys.time()) {
  since <- as.POSIXct(now, tz = "UTC") - feed_suggestion_window * 86400
  if (identical(store$mode, "postgres")) {
    return(DBI::dbGetQuery(
      store$pool,
      paste(
        "WITH read AS MATERIALIZED (SELECT entry_id FROM entry_state",
        "WHERE reader_id = $1 AND (last_opened_at >= $2 OR starred OR saved)",
        "ORDER BY last_opened_at DESC NULLS LAST, entry_id LIMIT $3)",
        "SELECT DISTINCT e.entry_id, e.feed_id, e.title, e.url AS story_url,",
        "link[1] AS url",
        library_from_sql(),
        library_document_joins_sql(),
        "JOIN documents d ON d.document_id =",
        library_document_sql(),
        "CROSS JOIN LATERAL regexp_matches(d.markdown, $4, 'gi') link",
        "WHERE e.entry_id IN (SELECT entry_id FROM read) AND",
        library_visible_sql()
      ),
      params = list(
        reader_id,
        format(since, tz = "UTC", usetz = TRUE),
        feed_suggestion_stories,
        document_link_pattern
      )
    ))
  }

  state <- store$memory$state
  opened_at <- as.POSIXct(state$last_opened_at, tz = "UTC")
  read <- state$reader_id == reader_id &
    ((opened_at >= since) %in% TRUE | state$starred | state$saved)
  ids <- state$entry_id[order(opened_at, decreasing = TRUE)]
  ids <- utils::head(
    ids[ids %in% state$entry_id[read]],
    feed_suggestion_stories
  )
  documents <- store_list_documents(store, reader_id, ids)
  entries <- store$memory$entries
  links <- lapply(documents, function(document) {
    found <- regmatches(
      document$markdown,
      gregexpr(
        document_link_pattern,
        document$markdown,
        ignore.case = TRUE,
        perl = TRUE
      )
    )[[1L]]
    if (!length(found)) {
      return(NULL)
    }
    entry <- entries[match(document$entry_id, entries$entry_id), ]
    unique(data.frame(
      entry_id = entry$entry_id,
      feed_id = entry$feed_id,
      title = entry$title,
      story_url = entry$url,
      url = sub(
        document_link_pattern,
        "\\1",
        found,
        ignore.case = TRUE,
        perl = TRUE
      )
    ))
  })
  do.call(rbind, unname(links)) %||%
    data.frame(
      entry_id = character(),
      feed_id = character(),
      title = character(),
      story_url = character(),
      url = character()
    )
}

# Sites that at least two of those stories link to, with at least two different
# pages, so a sponsor in every footer doesn't count.
sites_to_follow <- function(links, followed = character(), limit = 5L) {
  links$host <- site_host(links$url)
  links[c("path", "page")] <- link_pages(links$url)
  image <- "[.](avif|gif|jpe?g|png|svg|webp|mp[34]|pdf)$"
  links <- links[
    !is.na(links$host) & !grepl(image, links$path, ignore.case = TRUE),
    ,
    drop = FALSE
  ]
  # Following one writer on a shared host doesn't mean following them all.
  known <- setdiff(c(followed, site_host(links$story_url)), shared_hosts)
  hosts <- unique(links$host)
  hosts <- hosts[
    !same_site(hosts, known) &
      !hosts %in% shared_hosts &
      !vapply(
        hosts,
        \(host) {
          any(endsWith(paste0(".", host), paste0(".", unfollowable_sites)))
        },
        logical(1)
      )
  ]
  sites <- lapply(hosts, function(host) {
    found <- links[links$host == host, , drop = FALSE]
    stories <- found[!duplicated(found$entry_id), , drop = FALSE]
    if (nrow(stories) < 2L || length(unique(found$page)) < 2L) {
      return(NULL)
    }
    site <- data.frame(
      host = host,
      stories = nrow(stories),
      feeds = length(unique(stories$feed_id))
    )
    site$titles <- list(stories$title)
    site
  })
  sites <- do.call(rbind, sites) %||%
    data.frame(host = character(), stories = integer(), feeds = integer())
  sites <- sites[order(-sites$feeds, -sites$stories, sites$host), ]
  rownames(sites) <- NULL
  utils::head(sites, limit)
}

store_list_settled_sites <- function(store, reader_id) {
  if (identical(store$mode, "postgres")) {
    return(
      DBI::dbGetQuery(
        store$pool,
        "SELECT host FROM settled_sites WHERE reader_id = $1 ORDER BY host",
        params = list(reader_id)
      )$host
    )
  }
  sort(as.character(store$memory$settled_sites[[reader_id]]))
}

store_settle_site <- function(store, reader_id, host, settled = TRUE) {
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      if (settled) {
        paste(
          "INSERT INTO settled_sites (reader_id, host) VALUES ($1, $2)",
          "ON CONFLICT DO NOTHING"
        )
      } else {
        "DELETE FROM settled_sites WHERE reader_id = $1 AND host = $2"
      },
      params = list(reader_id, host)
    )
    return(invisible(host))
  }
  change <- if (settled) union else setdiff
  sites <- store$memory$settled_sites %||% list()
  sites[[reader_id]] <- change(as.character(sites[[reader_id]]), host)
  store$memory$settled_sites <- sites
  invisible(host)
}

# Archived Feeds count as followed, so Rill doesn't offer one straight back.
suggested_sites <- function(store, reader_id) {
  feeds <- store_list_feeds(store, reader_id, active_only = FALSE)
  sites_to_follow(
    store_opened_links(store, reader_id),
    followed = c(
      site_host(c(feeds$site_url, feeds$feed_url)),
      store_list_settled_sites(store, reader_id)
    )
  )
}

suggested_site_reason <- function(titles) {
  titles <- ifelse(is.na(titles), "Untitled story", titles)
  shown <- paste0("\u201c", utils::head(titles, 2L), "\u201d")
  more <- length(titles) - length(shown)
  if (more > 0L) {
    shown <- c(shown, paste(more, "more"))
  }
  paste0(
    "Linked from ",
    length(titles),
    " stories: ",
    if (length(shown) > 2L) {
      paste0(shown[[1L]], ", ", shown[[2L]], ", and ", shown[[3L]])
    } else {
      paste(shown, collapse = " and ")
    },
    "."
  )
}

# `settled` names the sites the Reader has decided about since opening the
# dialog, which stay in place as Feeds do in `feed_review_ui()`.
feed_suggestions_ui <- function(sites, settled = character()) {
  if (!nrow(sites)) {
    return(NULL)
  }
  shiny::tags$section(
    class = "feed-tool-section feed-review",
    shiny::tags$h3("Sites your stories link to"),
    shiny::tags$p(
      class = "feed-tool-help",
      paste(
        "At least two stories you opened, starred, or saved lately link to each",
        "of these. Rill contacts a site only when you add it."
      )
    ),
    shiny::tags$ul(lapply(seq_len(nrow(sites)), function(index) {
      host <- sites$host[[index]]
      choice <- if (host %in% names(settled)) settled[[host]] else "open"
      button <- \(label, action) {
        feed_row_button(label, action, host, "suggested_sites")
      }
      shiny::tags$li(
        `data-row` = host,
        class = if (choice != "open") "is-settled",
        source_mark_ui(host),
        shiny::tags$div(
          shiny::tags$strong(host),
          shiny::tags$p(switch(
            choice,
            add = "Added to your Library.",
            dismiss = "Rill won't suggest this site again.",
            open = suggested_site_reason(sites$titles[[index]])
          ))
        ),
        shiny::tags$div(
          class = "feed-review-actions",
          switch(
            choice,
            dismiss = button("Undo", "undo"),
            open = shiny::tagList(
              button("Add feed", "add"),
              button("Not for me", "dismiss")
            )
          )
        )
      )
    }))
  )
}

feed_suggestions_server <- function(
  input,
  session,
  store,
  actor_id,
  feed_search
) {
  sites <- shiny::reactiveVal(NULL)
  settled <- shiny::reactiveVal(character())
  session$output$feed_suggestions <- shiny::renderUI({
    shiny::req(sites())
    feed_suggestions_ui(sites(), settled())
  })
  start <- function() {
    settled(character())
    sites(suggested_sites(store, actor_id))
    feed_suggestions_ui(shiny::isolate(sites()))
  }
  settle <- function(host, choice = NULL) {
    store_settle_site(store, actor_id, host, !is.null(choice))
    choices <- settled()
    choices <- choices[names(choices) != host]
    if (!is.null(choice)) {
      choices[[host]] <- choice
    }
    settled(choices)
  }

  shiny::observeEvent(input$suggested_sites, {
    choice <- input$suggested_sites$action
    host <- as.character(input$suggested_sites$ids)
    shiny::req(length(host) == 1L, host %in% sites()$host)
    switch(
      choice,
      add = feed_search$look(host),
      dismiss = settle(host, "dismiss"),
      undo = settle(host)
    )
  })
  # A site's Feed can live elsewhere, so the site itself is settled too.
  shiny::observeEvent(feed_search$added(), {
    if (feed_search$added() %in% sites()$host) {
      settle(feed_search$added(), "add")
    }
  })

  list(start = start)
}
