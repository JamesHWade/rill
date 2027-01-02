# Rill <img src="man/figures/logo.png" align="right" height="139" alt="Rill hex sticker: an otter reading a book in a stream." />

<!-- badges: start -->
[![R-CMD-check](https://github.com/JamesHWade/rill/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/JamesHWade/rill/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

Rill is a personal feed reader, packaged as an R package with a Shiny app. It
follows RSS, Atom, and JSON feeds, keeps a clean copy of each article, and
remembers what you have read, starred, and saved. Three optional features use a
language model: Ask Rill answers questions about the story you are reading,
Orientation suggests what to read next, and the newsletter writes about your
week's stories. All three work from Rill's saved copy of each article. Ask Rill
and Orientation say when they go beyond it.

![The Rill reader: views and feeds on the left, unread stories grouped by day in the middle, and an article on the right with its toolbar above it.](man/figures/README-reader.png)

## Features

- Reads RSS, Atom, and JSON feeds. Give it a website address and it finds the
  feed.
- Plays podcast episodes and YouTube videos in the article.
- Sorts feeds into Groups. A feed can belong to several Groups, and OPML import
  and export keep them.
- Shows Unread, All, Starred, Saved, Today, This week, and This month views.
  The calendar views follow your browser's time zone. Stories leave Unread after
  30 days and stay under All.
- Searches titles, authors, and the text of every article in your Library, read
  or not.
- Opens a story straight from the feed's text, then fetches the full article
  in the background with [Defuddle](https://github.com/kepano/defuddle). Pages
  that need a login can be captured in your own browser and sent to Rill.
- Previews links in a story without leaving it, and adds the ones worth keeping
  to your Library.
- Saves links from an [iPhone's share sheet](integrations/iphone/), from
  [Chrome](integrations/browser/), or pasted into the app, then gets their text.
- Highlights passages in a story, keeps your notes on them, and lists them all on
  one page.
- [Link to a passage](docs/deployment/local.md#cite-a-passage) in an exact
  reading copy. The optional [Rill Passages plugin](integrations/obsidian/)
  lets you develop it in Obsidian and jump back to your paragraph.
- Follow one reading question from Highlights. Rill finds related stories in
  your Library. You can also let the question guide Orientation or the
  newsletter. Each has its own sharing choice.
- Ask Rill answers questions about the open story, or a passage you select in
  it, and links its answers to the exact words they rest on. When a question
  reaches past the story, it searches your Library, your highlights and the web.
  You can [save an answer](docs/deployment/local.md#save-answers-as-notes) to
  Obsidian or another folder of notes.
- Orientation, when turned on, picks up to three unread stories and shows the
  passage behind each pick.
- The newsletter, when turned on, writes one issue a week about the stories that
  came in, in the manner of a different writer each time.
- Text settings change the size, typeface, and line length of articles on each
  device.
- Keyboard shortcuts: <kbd>J</kbd> and <kbd>K</kbd> for the next and previous
  story, <kbd>/</kbd> to search, <kbd>S</kbd> to save, <kbd>F</kbd> to star,
  <kbd>H</kbd> to highlight, <kbd>A</kbd> for Ask Rill, and <kbd>?</kbd> for
  the rest.
- Each story has its own address, so the browser's Back button, a reload, and a
  bookmark all work.

## Try the demo

Rill needs R 4.3 or later. Install it from GitHub with
[pak](https://pak.r-lib.org), then start the app:

```r
# install.packages("pak")
pak::pak("JamesHWade/rill")

shiny::runApp(rill::rill_app())
```

Without a database, Rill opens six stories that tour the app and keeps
everything in memory, so your changes disappear when R restarts. Orientation
and the newsletter show fixed samples, and Ask Rill works once a model provider
is set up.

## Keep your reading

The simplest way to use Rill every day is to run it on a Mac you own and open it
from your phone through [Tailscale](https://tailscale.com). With R, PostgreSQL,
and Tailscale installed, run this from a clone:

```sh
bash inst/local/rill install
```

It starts Rill when you log in, checks feeds hourly, saves a backup each night,
and prints the address for your phone. Only your Tailscale account can open it.
The [Mac guide](https://github.com/JamesHWade/rill/blob/main/docs/deployment/local.md)
covers setup, updates, and moving an existing Library.

To run Rill another way, point `DATABASE_URL` at a PostgreSQL database. Rill
creates and updates its tables when it starts:

```text
DATABASE_URL=postgresql://user:password@host.example/rill?sslmode=require
RILL_ACTOR_ID=reader
```

Add feeds from **Manage feeds** in the Library, or import an OPML file from
another reader. From R, `read_opml()` and `write_opml()` do the same
conversion.

To ask questions about stories, set `RILL_AGENT_MODEL` to any model that
[`ellmer::chat()`](https://ellmer.tidyverse.org/reference/chat.html) accepts,
along with that provider's API key and a link to its data policy:

```text
RILL_AGENT_MODEL=openai/gpt-6.1-terra
OPENAI_API_KEY=your-key
RILL_AGENT_POLICY_URL=https://openai.com/policies/row-privacy-policy/
```

Rill shows you the link and asks before it sends the first question. A model
that runs on the same machine, through Ollama, needs neither a key nor a link.
On your own computer, you can also use your
[ChatGPT plan](vignettes/articles/agents.Rmd#use-a-chatgpt-plan) instead of a
key.

The [configuration article](https://github.com/JamesHWade/rill/blob/main/vignettes/articles/configuration.Rmd)
lists every setting.

## Learn more

- [Configuration](https://github.com/JamesHWade/rill/blob/main/vignettes/articles/configuration.Rmd):
  every environment variable, grouped by feature.
- [Ask Rill and Orientation](https://github.com/JamesHWade/rill/blob/main/vignettes/articles/agents.Rmd):
  what the model features do and what they send to your provider.
- [Reading copies](https://github.com/JamesHWade/rill/blob/main/vignettes/articles/reading-copies.Rmd):
  how Rill prepares full articles and accepts links and pages you send it.
- [Running Rill for others](https://github.com/JamesHWade/rill/blob/main/vignettes/articles/hosting.Rmd):
  sign-in, scheduled polling, admitting readers, and telemetry.

## Development

Rill uses the standard devtools workflow and [Air](https://posit-dev.github.io/air/)
for formatting. From a clone:

```r
source("scripts/bootstrap.R") # install development dependencies
devtools::test()
shiny::runApp() # runs app.R against the working copy
```

Set `RILL_TEST_DATABASE_URL` to a disposable PostgreSQL database to run the
PostgreSQL tests too. Design decisions are recorded in
[`docs/adr/`](https://github.com/JamesHWade/rill/tree/main/docs/adr), and
`CONTEXT.md` defines the terms used in the code.

Every PR runs Air and the test suite with PostgreSQL. On a GitHub stack, the
lowest open PR and the top PR also run the five R package checks and the
container build and smoke tests. This checks the next change to land and the
combined result. Standalone PRs and pushes to `main` or `master` run everything.
