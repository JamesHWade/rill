# Reopening a Conversation

This offline experiment for [#124](https://github.com/JamesHWade/rill/issues/124)
uses shinychat 0.5.1 and Rill's real Ask Rill path. Run
`Rscript prototypes/conversation-history/test.R` from the repository root
with `RILL_TEST_DATABASE_URL` pointing to a disposable PostgreSQL database.
The test also runs in memory. The only HTTP requests go to a loopback
fixture. Each PostgreSQL run creates and drops a fresh test schema.

With Chrome installed, run `npm ci --prefix scripts/browser` once, then
`Rscript prototypes/conversation-history/test.R --browser`. This also opens
the display client in headless Chrome on loopback. The test uses touch at
390 pixels and the keyboard at 1440 pixels. It searches, checks the passage
behind each answer, switches Conversations, reloads and starts a new chat
against each store.
These checks exercise the shinychat widget in isolation.

The working Deputy client never registers for history. A display client
receives fresh question and answer turns. Its store checks them against
completed Runs and saves only a title, timestamps and ordered references.
Every read checks access, the pinned copy and the chain of prior exchanges.
If any exchange is unavailable the whole Conversation is unavailable.
The display client has no submission handler. Model titles and automatic
eviction are off.

The panel's `chat_append_message()` chunks alone do not trigger the history
callback in shinychat 0.5.1. In the fixture, `chat_append()` opens one message
and waits for Rill to replace the draft with the final text. Only a completed
exchange adds validated turns to the display client. The test counts the
messages sent by the mock session and checks that an interruption leaves
both new and reopened history unchanged. This exercises presentation after
a scripted Run. Switching Conversations during live execution and routing
Stop to the right Run still need testing before connecting the app.

Deletion clears the title and removes the indexed exchanges under the same Reader lock. Keys for the Conversation
and first Run survive to reject writes from stale tabs, including a late save
with a different Conversation ID. Tests cover real history hooks, two
Conversations, a follow-up question, a fresh R process on PostgreSQL, rename,
search, rejected private context, retained feedback and loss of access. Switching
chats in another tab cannot undo a rename. An explicit rename succeeds
only while the saved title and Runs match what that tab last opened or saved.
A rejected save or deletion shows a warning in that tab. Reopen history
to see the current version before trying again. The notice never includes a
title or question.

The app and the prototype share the exchange store. The app groups questions
by reading copy. The prototype can also delete one indexed Conversation while
preserving another on the same copy. Deletion tests check both the latest
answer and the reading copy, as well as the separate saved rating.

The fixture repeats navigation and deletion after advancing the retention
clock by 31 days. Only an already validated, ordered index can reopen an
archived exchange. An archived exchange cannot start a new Conversation,
supply model context or authorize a Retry.
