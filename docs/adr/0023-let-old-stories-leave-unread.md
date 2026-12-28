---
status: accepted
---

# Let old stories leave Unread

A story waits in Unread for 30 days from the date shown on it, which is when it
was published or, without a date, when it arrived. After that it leaves Unread
without being marked as read. It stays in All stories, in its Feed, and in
search.

A story that the Reader opened, starred, saved, or captured waits until they
read it. Those are the acts that keep a story when its Feed is archived
([ADR 0015](0015-archive-feeds-and-keep-what-was-read.md)).

Feeds bring more than anyone reads. One Library gathered more than 15,000 unread
stories in four months, and fewer than one in ten were from the last 30 days. A
count that only grows says nothing about what to read next.

## What follows

- Lists, counts, bulk changes, and Orientation share one rule, so they agree.
  Orientation no longer considers a story older than 30 days unless the Reader
  kept it, and drops an open pick once its story leaves Unread. Picks the Reader
  finished keep their place.
- The dot on a story still means that the Reader hasn't read it, so an old story
  keeps its dot in All stories.
- A Feed's back catalog doesn't enter Unread when the Reader follows it.
- A story that arrives more than 30 days after its date never enters Unread.
- Rill works this out when it reads the Library and stores nothing, so changing
  the number of days brings stories back.

## Considered options

- **Mark old stories as read.** Rejected: Rill would record reading that never
  happened, and Reading History would be wrong.
- **Clear the backlog once.** Rejected: it would grow back at the same rate.
- **Count the 30 days from when a story arrived.** Rejected: following a Feed
  would put its whole archive in Unread for a month.
- **Wait 7 or 14 days.** Rejected by the Reader, who chose 30.
