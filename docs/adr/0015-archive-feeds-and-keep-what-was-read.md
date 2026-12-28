---
status: accepted
---

# Archive Feeds and keep what was read

Archiving a Feed deactivates the Reader's Subscription. New stories stop. The
stories that Reader opened, starred, or saved stay in their Library, with their
shared reading copies, until the Reader restores the Feed and the rest return.

This changes ADR 0007, where deactivating a Subscription hid every Entry except
the Reader's own Captures. That made tidying a Library costly: a starred story
vanished with the Feed that brought it. Rill now treats an explicit act on a
story the way it treats a Capture. An Entry the Reader never opened, starred, or
saved is still unavailable, and so are its Documents.

A story with a Highlight was opened, so it stays as well, along with the copy that
was highlighted ([ADR 0020](0020-keep-highlights-with-the-copy-they-were-made-in.md)).

## Suggesting Feeds to archive

**Manage feeds** lists up to eight Feeds that look finished with, and why:

- three or more stories arrived in the last 90 days, and the Reader opened,
  starred, or saved none of them
- nothing new has arrived for a year, and nothing old was opened lately
- the site says that the Feed is gone for good

The first two apply only after a Feed has been followed for 90 days, and the
first only while the Reader is opening other stories, so a holiday doesn't put
the whole Library on the list. **Keep** stops the suggestion for six months.

Opening a story isn't User Engagement, and this doesn't make it so. The rules
count openings to phrase a question about a Feed. They don't rank stories, reach
an agent, or change anything until the Reader answers.

## Considered options

- **Archive Feeds automatically after a period.** Rejected: silence would then
  mean two different things, and a Reader would find out by missing something.
- **A third Subscription state beside active and inactive.** Rejected: the two
  would have differed only in whether starred stories survive, and nobody wants
  the version that loses them.
- **Score each Feed.** Rejected: a number needs explaining, and a sentence such
  as "9 new stories in the last three months, none opened" already explains
  itself.
