---
status: accepted
---

# Publish the newsletter only after checks

Once a week, an agent writes a short issue about what came into the Reader's
Library, in the manner of a writer they like. The Reader wanted it to be
entertaining, which pulls a model toward things it made up. So nobody reads an
issue that hasn't passed checks made by code.

One Agent Run has several steps. Each is a new agent with no tools:

1. Pick up to 14 stories from the titles, sites and lengths of everything new
   that week.
2. Write from the full text of those stories, following a short brief for the
   form.
3. Edit the draft against the stories, with the problems that code found in it.

Code then looks for things a reader couldn't forgive: words in quotation marks
that aren't in any story, links that don't go to a story, and web addresses or
HTML. The editor gets one more try. If a problem is still there, nothing is
published and the page says why. Odd numbers and phrases that sound
machine-written go to the editor as warnings, because a sum or a quoted phrase
can be right.

Any step may answer that the stories can't carry an issue. Then there is none
that week, and the page gives the reason.

An issue lives in its own table and on its own page. It never becomes a Feed
Entry or a Document, so Ask Rill and Orientation can't quote it as a source.

The newsletter is off until the Reader turns it on. It has its own confirmation,
because it sends more than Orientation does: titles from the whole week, read or
not, and longer texts.

## Considered options

- **One prompt that picks, writes and corrects itself.** It costs less, but a
  model defends what it just wrote. In trials the separate editor cut more.
- **Let the agent call tools to search the Library.** The checks need to know
  exactly what the writer saw, and a fixed set of stories makes that simple.
- **Publish with a warning beside doubtful quotations.** That hands the Reader
  the work that the checks are for.
- **Add issues to the Library as a feed.** They'd be easy to read there, but the
  agent's writing would sit among sources, and could be picked and cited as one.
- **A single house voice.** Six forms keep the weeks different, and each one
  rules out the general summary that a model falls back on.

## Consequences

- The checks catch invented quotations, not every wrong claim. Each fact links to
  its story, so the Reader can look.
- Issues don't expire with the Agent Runs that wrote them. They are deleted with
  the Reader.
- Rill writes only while it's running. On the Reader's own Mac it doesn't need to
  be open ([ADR 0019](0019-write-the-newsletter-while-nobody-has-rill-open.md)).
  Elsewhere, an issue due on Sunday morning may start when they first look.
- An issue names the writer whose form it borrows and says that they had nothing
  to do with it.
