---
status: accepted
---

# Suggest Feeds from the links in opened stories

**Manage feeds** lists up to five sites that a Reader's stories keep linking to
and offers to add their Feeds. A site is on the list when at least two stories
the Reader opened, starred, or saved in the last six months link to it, and
those links go to at least two different pages. The second rule leaves out a
sponsor or a sign-up page repeated in every footer. The row names the stories,
so the Reader can judge the suggestion by who made it.

Two links that differ only after the `?` are usually one page, since a sponsor's
link often says which story it was in. The exceptions are parameters that name a
page, such as WordPress's `p`, which Rill keeps in a short list.

Rill reads the links from reading copies it already has. It doesn't contact a
suggested site, load its icon, or send its address anywhere until the Reader
presses **Add feed**, which looks for a Feed the way a typed address does.

The list leaves out:

- sites the Reader already follows, including archived ones
- sites the Reader has added from the list or turned down, which Rill remembers
- places where a link is to a page, a product, or a profile, such as Wikipedia,
  GitHub, and social networks

A writer with their own address on a shared host, such as
`name.substack.com`, counts as a site. The host's front page doesn't.

## Consequences

Stories brought in with only a summary have few links, so they contribute
little. A site can be suggested and turn out to have no Feed. Rill says so when
the Reader tries to add it, since checking first would mean contacting sites
nobody asked about.

## Considered options

- **Ask a model for similar Feeds.** Rejected for now: it would send a Reader's
  Subscriptions to a provider, invent some Feeds, and give no reason a Reader
  could check.
- **Use a directory of Feeds or what other Readers follow.** Rejected: a
  directory says what's popular, and one Reader's Library is private to them.
- **Check each site for a Feed before suggesting it.** Rejected: opening a dialog
  would tell every listed site about the Reader.
- **Put suggestions beside the stories.** Rejected: a Reader who came to read
  shouldn't be asked to manage their Library.
