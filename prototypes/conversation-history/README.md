# Reopening a completed exchange

This offline experiment for [#124](https://github.com/JamesHWade/rill/issues/124)
uses shinychat 0.5.1 and Rill's real Ask Rill path. Run
`Rscript prototypes/conversation-history/test.R` from the repository root
with `RILL_TEST_DATABASE_URL` pointing to a disposable PostgreSQL database.
The test also runs in memory. The only HTTP requests go to a loopback
fixture. Each PostgreSQL run creates and drops a fresh test schema.

Each Conversation contains one completed question and answer. The working
Deputy client never registers for history. A display client receives two
fresh text turns. Its store checks the turns against the Reader's completed
Run and saves only a title, timestamps and references. On every read it
checks access, compares the pinned copy and rebuilds the answer with
verified passages. The display client has no submission handler. Model
titles and automatic eviction are off.

Deletion removes the title and hides the record. Keys for the Conversation
and Run survive to reject writes from stale tabs, including a late save
with a different Conversation ID. Tests cover real history hooks, two
Conversations, new sessions and a new PostgreSQL connection, rename,
search, rejected private context, deletion and loss of access. Switching
chats in another tab cannot undo a rename. An explicit rename succeeds
only while the saved title matches what that tab last opened or saved.
After a conflict, reopen the Conversation before renaming it again. The
prototype does not yet notify the stale tab of the conflict.

This is a test of the store boundary. The app still reads the Run ledger
directly. That ledger still holds the text, so deleting a prototype row
does **not** erase a Reader's history. Before enabling deletion, migrate
existing exchanges, remove the fallback that can reopen a deleted answer,
protect feedback and Retry references, and enforce the 30-day retention
contract. Multi-turn navigation and phone and desktop verification remain
open. No live migration or app setting is included.
