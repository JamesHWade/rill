---
status: accepted
---

# Keep and show conversations in Rill

Rill has always stored its own conversations: each finished answer, with its
question and passages, in `conversation_exchanges`. But it listed them with
shinychat's history drawer, through a store that translated them into shinychat's
format and back, attached again for every story.

The next shinychat (0.6) removes that. `chat_enable_history()` always errors, and
history belongs to `chat_server()`, which also runs the chat loop, talks to the
model and saves a tree of its own. Rill can't hand those over. Its answers outlive
the tab that asked, another session can join one on its way, each story has
conversations of its own, and an answer is only saved once its passages are checked.

Rill now draws the list and the pencil on a question itself, from the records it
already keeps. shinychat still draws the messages and the question box, and
`chat_ui(history = FALSE)` tells it that Rill keeps the history. This works with
shinychat 0.5.1 and with its development version, so Rill stays on the release.

This supersedes what [ADR 0002](0002-keep-reader-semantics-in-rill-and-accepted-knowledge-in-graft.md)
and [ADR 0003](0003-persist-conversations-and-accepted-reading-artifacts.md) say
about shinychat providing durable history.

## Consequences

- Rill reads a story's conversations when the Reader opens the list, and no longer
  with every story.
- A Reader can open another conversation while an answer is on its way.
- Rill still relies on the class names of shinychat's messages, question box and
  send button. The browser checks cover each of them.
- Going back to an earlier version of an edited question, which shinychat's own
  history offers, would be for Rill to build.
