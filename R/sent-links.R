# A Sent Link is a story whose text Rill doesn't have yet (ADR 0033). It has a
# Feed Entry under Local captures and a row in `sent_links`, but no Document.
# The row goes when a Document of the Reader's arrives, whoever brought it.

sent_link_attempts <- 5L

# Long enough for the slowest fetch. After that, another process may try.
sent_link_lease <- 300

# A little under an hour, so each hourly check tries again.
sent_link_pause <- 45 * 60

# What an address can lose and still name the same page. The browser extension
# has the same list.
tracking_parameter <- paste0(
  "^(utm_\\w+|mc_[ce]id|fbclid|gclid|gbraid|wbraid|dclid|msclkid|igshid)",
  "(=|$)"
)

without_tracking <- function(url) {
  page <- sub("#.*$", "", url)
  address <- sub("\\?.*$", "", page)
  if (identical(address, page)) {
    return(url)
  }
  query <- strsplit(substring(page, nchar(address) + 2L), "&", fixed = TRUE)
  query <- grep(
    tracking_parameter,
    query[[1L]],
    ignore.case = TRUE,
    invert = TRUE,
    value = TRUE
  )
  paste0(
    address,
    if (length(query)) paste0("?", paste(query, collapse = "&")),
    substring(url, nchar(page) + 1L)
  )
}

# What to call a page that Rill hasn't read.
sent_link_title <- function(url) {
  paste0(link_preview_host(url), link_preview_path_hint(url))
}

# Sending a link, saving a page, and deleting either take turns, so that none of
# them works from what another is about to change.
lock_captures <- function(store, reader_id) {
  if (identical(store$mode, "postgres")) {
    DBI::dbGetQuery(
      store$pool,
      "SELECT pg_advisory_xact_lock(hashtextextended($1::text, 20270102))",
      params = list(reader_id)
    )
  }
  invisible(NULL)
}

with_capture_lock <- function(store, reader_id, work) {
  store_transaction(store, function(tx) {
    lock_captures(tx, reader_id)
    work(tx)
  })
}

# The story with this address, apart from the one named by `except`.
find_linked_entry <- function(store, reader_id, url, except = NULL) {
  for (address in unique(c(url, without_tracking(url)))) {
    entry <- link_preview_find_library_entry(store, reader_id, address, except)
    if (!is.null(entry)) {
      return(entry)
    }
  }
  # Feeds often add tracking to the addresses of their stories.
  store_find_tracked_entry(store, reader_id, url, except)
}

# Keeps a link, unless its page is in the Library already. `title` is what the
# sender called it, until Rill reads the page.
send_link <- function(
  store,
  reader_id,
  url,
  title = NULL,
  sent_from = "link_endpoint",
  now = utc_now()
) {
  url <- sub("#.*$", "", capture_public_url(url, "url"))
  if (nchar(url) > 4096L) {
    capture_abort("The address is too long.")
  }
  # Rill would keep the password, show it, and never send it to the site.
  if (grepl("^[^/]*//[^/?#]*@", url)) {
    capture_abort("Take the user name and password out of the address.")
  }
  page_url <- without_tracking(url)
  title <- trimws(gsub("[[:space:]]+", " ", title %||% ""))
  # Some apps share an address as its own title.
  if (grepl("^[a-z]+://[^ ]*$", title, ignore.case = TRUE)) {
    title <- ""
  }
  feed <- capture_feed()
  entry <- capture_entry(
    list(
      source_url = url,
      canonical_url = page_url,
      title = if (nzchar(title)) {
        substr(title, 1L, 1000L)
      } else {
        sent_link_title(page_url)
      },
      author = NA_character_,
      published_at = NA_character_,
      markdown = ""
    ),
    feed,
    reader_id,
    now
  )
  entry$summary <- NA_character_

  with_capture_lock(store, reader_id, function(tx) {
    # The story a link made keeps its ID when the page turns out to go by another
    # address.
    known <- find_linked_entry(tx, reader_id, url) %||%
      store_get_entry(tx, reader_id, entry$entry_id)
    if (!is.null(known)) {
      return(list(
        created = FALSE,
        entry_id = known$entry_id,
        title = known$title
      ))
    }
    store_upsert_feed(tx, feed)
    store_subscribe_feed(tx, reader_id, feed$feed_id, folder = feed$folder)
    store_upsert_entries(tx, entry)
    store_insert_sent_link(tx, reader_id, entry$entry_id, url, sent_from, now)
    store_record_event(
      tx,
      list(
        event_id = rill_id("link-event", reader_id, entry$entry_id, now),
        reader_id = reader_id,
        entry_id = entry$entry_id,
        session_id = rill_id("link-session", reader_id, entry$entry_id, now),
        event_type = "link_sent",
        happened_at = now,
        surface = sent_from,
        position = NA_integer_,
        payload = list()
      )
    )
    list(created = TRUE, entry_id = entry$entry_id, title = entry$title)
  })
}

# Answers a device that sent a link, without waiting for the page. `message`, or
# the `error` when Rill refuses, is for showing as it is. That's all an iPhone
# Shortcut has to do.
receive_link <- function(store, links, payload, reader_id) {
  if (!is.list(payload) || is.null(names(payload))) {
    capture_abort("The request body must be a JSON object.")
  }
  url <- trimws(capture_string(payload, "url", max_chars = 4096L))
  if (is.na(url) || !nzchar(url)) {
    capture_abort("There's no link to save.")
  }
  if (is.null(tryCatch(validate_public_http_url(url), error = \(error) NULL))) {
    capture_abort("Rill can save only public web addresses.")
  }
  title <- capture_string(payload, "title")
  sent <- send_link(store, reader_id, url, title = if (!is.na(title)) title)
  if (sent$created) {
    links$request(reader_id, sent$entry_id)
  }
  list(
    status = if (sent$created) 201L else 200L,
    body = list(
      status = if (sent$created) "created" else "known",
      message = if (sent$created) {
        "Saved to Rill"
      } else {
        "Already in your Library"
      },
      entry_id = sent$entry_id
    )
  )
}

sent_link_key <- function(reader_id, entry_id) {
  paste(reader_id, entry_id, sep = "\r")
}

store_insert_sent_link <- function(
  store,
  reader_id,
  entry_id,
  url,
  sent_from,
  now
) {
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      paste(
        "INSERT INTO sent_links",
        "(reader_id, entry_id, url, sent_from, sent_at, next_attempt_at)",
        "VALUES ($1, $2, $3, $4, $5, $5)"
      ),
      params = list(reader_id, entry_id, url, sent_from, now)
    )
  } else {
    store$memory$sent_links[[sent_link_key(reader_id, entry_id)]] <- list(
      reader_id = reader_id,
      entry_id = entry_id,
      url = url,
      sent_from = sent_from,
      sent_at = now,
      attempts = 0L,
      next_attempt_at = now,
      token = NA_character_,
      reason = NA_character_
    )
  }
  invisible(entry_id)
}

store_get_sent_link <- function(store, reader_id, entry_id) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      "SELECT * FROM sent_links WHERE reader_id = $1 AND entry_id = $2",
      params = list(reader_id, entry_id)
    )
    return(if (nrow(rows)) as.list(rows[1L, , drop = FALSE]))
  }
  store$memory$sent_links[[sent_link_key(reader_id, entry_id)]]
}

sent_link_time <- function(value) {
  as.POSIXct(value, tz = "UTC")
}

# `fetching` while a process has it, `waiting` when Rill will try by itself, and
# `stopped` when only the Reader can ask again.
sent_link_state <- function(link, now = Sys.time()) {
  due <- sent_link_time(link$next_attempt_at)
  if (is.na(due)) {
    "stopped"
  } else if (!is.na(link$token) && due > now) {
    "fetching"
  } else if (link$attempts >= sent_link_attempts) {
    "stopped"
  } else {
    "waiting"
  }
}

# Links that Rill may fetch now, oldest first.
store_due_sent_links <- function(store, limit = 50L, now = Sys.time()) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT l.reader_id, l.entry_id FROM sent_links l",
        "JOIN readers r ON r.reader_id = l.reader_id",
        "WHERE r.status = 'active' AND l.next_attempt_at <= $1",
        "AND l.attempts < $2 ORDER BY l.sent_at, l.entry_id LIMIT $3"
      ),
      params = list(now, sent_link_attempts, limit)
    )
    return(lapply(seq_len(nrow(rows)), \(row) as.list(rows[row, ])))
  }
  readers <- store$memory$readers
  active <- readers$reader_id[readers$status == "active"]
  due <- Filter(
    function(link) {
      link$reader_id %in%
        active &&
        link$attempts < sent_link_attempts &&
        isTRUE(sent_link_time(link$next_attempt_at) <= now)
    },
    unname(store$memory$sent_links)
  )
  due <- due[order(vapply(due, `[[`, character(1), "sent_at"))]
  lapply(utils::head(due, limit), `[`, c("reader_id", "entry_id"))
}

# Takes a link for one process to fetch, or NULL when another has it or it isn't
# due. `retry` is the Reader asking, which starts the count again.
store_claim_sent_link <- function(
  store,
  reader_id,
  entry_id,
  retry = FALSE,
  now = Sys.time()
) {
  token <- rill_id("sent-link", reader_id, entry_id, utc_now(), stats::runif(1))
  until <- now + sent_link_lease
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "UPDATE sent_links SET token = $3, next_attempt_at = $4,",
        "attempts = CASE WHEN $6 THEN 1 ELSE attempts + 1 END",
        "WHERE reader_id = $1 AND entry_id = $2 AND",
        "(($6 AND token IS NULL) OR",
        "(next_attempt_at <= $5 AND ($6 OR attempts < $7)))",
        "RETURNING *"
      ),
      params = list(
        reader_id,
        entry_id,
        token,
        until,
        now,
        retry,
        sent_link_attempts
      )
    )
    return(if (nrow(rows)) as.list(rows[1L, , drop = FALSE]))
  }
  link <- store_get_sent_link(store, reader_id, entry_id)
  due <- isTRUE(sent_link_time(link$next_attempt_at) <= now)
  if (
    is.null(link) ||
      !((retry && is.na(link$token)) ||
        (due && (retry || link$attempts < sent_link_attempts)))
  ) {
    return(NULL)
  }
  link$token <- token
  link$next_attempt_at <- format(until, tz = "UTC", usetz = TRUE)
  link$attempts <- if (retry) 1L else link$attempts + 1L
  store$memory$sent_links[[sent_link_key(reader_id, entry_id)]] <- link
  link
}

# Gives a link that waited its turn the whole lease, just before its fetch. FALSE
# when it was deleted or filled, or when another process has it.
store_renew_sent_link <- function(store, link, now = Sys.time()) {
  until <- now + sent_link_lease
  if (identical(store$mode, "postgres")) {
    return(
      DBI::dbExecute(
        store$pool,
        paste(
          "UPDATE sent_links SET next_attempt_at = $4",
          "WHERE reader_id = $1 AND entry_id = $2 AND token = $3"
        ),
        params = list(link$reader_id, link$entry_id, link$token, until)
      ) ==
        1L
    )
  }
  held <- holds_sent_link(store, link)
  if (held) {
    key <- sent_link_key(link$reader_id, link$entry_id)
    store$memory$sent_links[[key]]$next_attempt_at <-
      format(until, tz = "UTC", usetz = TRUE)
  }
  held
}

# Whether `link` is still waiting for the process that claimed it. In a
# transaction, nothing else can claim it until the end.
holds_sent_link <- function(store, link) {
  if (identical(store$mode, "postgres")) {
    held <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT entry_id FROM sent_links",
        "WHERE reader_id = $1 AND entry_id = $2 AND token = $3 FOR UPDATE"
      ),
      params = list(link$reader_id, link$entry_id, link$token)
    )
    return(nrow(held) == 1L)
  }
  current <- store_get_sent_link(store, link$reader_id, link$entry_id)
  !is.null(current) && identical(current$token, link$token)
}

# The other story that has the page a link led to, if there is one.
find_sent_link_page <- function(store, link, urls) {
  for (url in unique(urls)) {
    known <- find_linked_entry(
      store,
      link$reader_id,
      url,
      except = link$entry_id
    )
    if (!is.null(known)) {
      return(known)
    }
  }
  NULL
}

# Removes a link whose page is in another story, which takes its star and saved
# state.
merge_sent_link <- function(store, link, entry_id) {
  entry <- store_get_entry(store, link$reader_id, link$entry_id)
  for (flag in c("starred", "saved")) {
    if (isTRUE(entry[[flag]])) {
      store_set_entry_flag(store, link$reader_id, entry_id, flag, TRUE)
    }
  }
  store_delete_sent_link(store, link$reader_id, link$entry_id)
}

# Records why there's no text. `again` is whether the failure may pass. `title`
# is what the page calls itself and `url` is where the link led, if Rill got that
# far. Gives the story to show for the link, or NULL when the link was deleted or
# filled in the meantime.
store_fail_sent_link <- function(
  store,
  link,
  reason,
  again = FALSE,
  title = NULL,
  url = NULL,
  now = Sys.time()
) {
  next_at <- if (again && link$attempts < sent_link_attempts) {
    now + sent_link_pause
  } else {
    as.POSIXct(NA)
  }
  with_capture_lock(store, link$reader_id, function(tx) {
    if (!holds_sent_link(tx, link)) {
      return(NULL)
    }
    if (!is.null(url)) {
      known <- find_sent_link_page(tx, link, url)
      # Links that fail can end at the same error page, so a link gives way only
      # to a story that has its text.
      if (
        !is.null(known) &&
          is.null(store_get_sent_link(tx, link$reader_id, known$entry_id))
      ) {
        merge_sent_link(tx, link, known$entry_id)
        return(list(entry_id = known$entry_id, merged = TRUE))
      }
    }
    if (identical(tx$mode, "postgres")) {
      DBI::dbExecute(
        tx$pool,
        paste(
          "UPDATE sent_links SET token = NULL, reason = $3,",
          "next_attempt_at = $4 WHERE reader_id = $1 AND entry_id = $2"
        ),
        params = list(link$reader_id, link$entry_id, reason, next_at)
      )
    } else {
      key <- sent_link_key(link$reader_id, link$entry_id)
      current <- tx$memory$sent_links[[key]]
      current$token <- NA_character_
      current$reason <- reason
      current$next_attempt_at <- format(next_at, tz = "UTC", usetz = TRUE)
      tx$memory$sent_links[[key]] <- current
    }
    store_describe_sent_link(
      tx,
      link$entry_id,
      title = if (store_scalar_string(title)) substr(title, 1L, 1000L),
      canonical_url = if (!is.null(url)) without_tracking(url)
    )
    list(entry_id = link$entry_id, merged = FALSE)
  })
}

# What Rill learned about a page that it couldn't read.
store_describe_sent_link <- function(
  store,
  entry_id,
  title = NULL,
  canonical_url = NULL
) {
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      paste(
        "UPDATE entries SET title = COALESCE($2, title),",
        "canonical_url = COALESCE($3, canonical_url) WHERE entry_id = $1"
      ),
      params = list(
        entry_id,
        title %||% NA_character_,
        canonical_url %||% NA_character_
      )
    )
  } else {
    entries <- store$memory$entries
    row <- entries$entry_id == entry_id
    entries$title[row] <- title %||% entries$title[row]
    entries$canonical_url[row] <- canonical_url %||% entries$canonical_url[row]
    store$memory$entries <- entries
  }
  invisible(entry_id)
}

# Saves the page that Rill fetched for a link. `capture` is a normalized capture
# of the address the link led to. Gives the story that has the page now, or NULL
# when the link was deleted or filled in the meantime.
store_fill_sent_link <- function(store, link, capture, now = utc_now()) {
  with_capture_lock(store, link$reader_id, function(tx) {
    if (!holds_sent_link(tx, link)) {
      return(NULL)
    }
    story <- find_sent_link_page(
      tx,
      link,
      c(capture$source_url, capture$canonical_url)
    )
    merged <- !is.null(story)
    if (merged) {
      merge_sent_link(tx, link, story$entry_id)
      if (is.null(store_get_sent_link(tx, link$reader_id, story$entry_id))) {
        return(list(entry_id = story$entry_id, merged = TRUE))
      }
      # That story was waiting for this text too.
    } else {
      story <- store_get_entry(tx, link$reader_id, link$entry_id)
    }
    saved <- save_capture(
      tx,
      capture,
      link$reader_id,
      received_at = now,
      acquisition_method = "link_capture",
      surface = link$sent_from,
      entry = story
    )
    list(
      entry_id = saved$entry_id,
      document_id = saved$document_id,
      merged = merged
    )
  })
}

# Part of saving a Document, so a story never has both. Gives whether there was a
# link.
store_clear_sent_link <- function(store, reader_id, entry_id) {
  if (identical(store$mode, "postgres")) {
    cleared <- DBI::dbExecute(
      store$pool,
      "DELETE FROM sent_links WHERE reader_id = $1 AND entry_id = $2",
      params = list(reader_id, entry_id)
    )
    return(invisible(cleared == 1L))
  }
  key <- sent_link_key(reader_id, entry_id)
  cleared <- !is.null(store$memory$sent_links[[key]])
  store$memory$sent_links[[key]] <- NULL
  invisible(cleared)
}

# Removes a link and the story that only the link brought. Gives FALSE, and
# leaves the story, when its text arrived first.
store_delete_sent_link <- function(store, reader_id, entry_id) {
  with_capture_lock(store, reader_id, function(tx) {
    cleared <- store_clear_sent_link(tx, reader_id, entry_id)
    if (cleared) {
      if (identical(tx$mode, "postgres")) {
        postgres_delete_captured_entry(tx, reader_id, entry_id)
      } else {
        memory_delete_captured_entry(tx, entry_id)
      }
    }
    invisible(cleared)
  })
}
