---
status: accepted
---

# Choose from the whole unread list

Orientation chose from the 36 newest unread stories. A Reader with 95 unread
never heard about the other 59, and a good story that arrived during a busy week
was never considered again.

Orientation now gets a list of up to 150 unread stories, newest first. The newest
12 come with as much text as fits, and the next 24 with their opening. The rest
are titles with a source and date. The agent can read any story in full before it
picks it, and Rill turns down a pick that the agent saw only in part. The page
says how many unread stories weren't checked.

Two other things change so that a check really starts over:

- The agent no longer sees the picks it's replacing. Rill used to ask it to keep
  their wording where it still held, which pulled it back to the same stories.
- The agent is told that a newer story isn't a better one.

## Fitting the list

One reply to the agent is at most 60,000 bytes. Most of each story's share went
to hashes, addresses, and provenance that the agent never used. Now it sees a
short name such as `s4`, the title, author, source, and date. Rill keeps the rest
and puts the real identifiers back. A story that takes 1,029 bytes the old way
takes about 180.

## Consent

Orientation now sends more than the Reader agreed to before: the titles of up to
150 unread stories, and the text of any the agent opens. As with questions
([ADR 0026](0026-let-ask-rill-look-beyond-the-story.md)), consent covers a Data
Destination and what may go there, so Rill asks again once. Until the Reader
agrees, the page keeps the picks it has and doesn't update. A model on the same
computer as Rill needs no consent, because nothing leaves.

## Considered options

- **Raise the limit and change nothing else.** Rill trims the list to fit, and
  with the old format it trims 150 stories back to 36.
- **Send the opening of every story.** At 95 stories each would get about 400
  bytes, and none could come with its full text. The agent would have to open
  every story it's curious about, and a check allows only a few requests.
- **Let the agent ask for the list one page at a time.** Each page is another paid
  request, and a model that likes the first page won't ask for the second.
- **Let Rill rank the list first.** A ranking that the Reader can't see would
  decide what the agent may consider.
- **Keep sending 36 stories until the Reader agrees.** There would be two kinds of
  Orientation to explain, and the page would have to say which one this is.

## Consequences

- The first visit after this change asks for consent again.
- A check costs about the same. The reply was already near its limit, and now
  holds more stories and fewer identifiers.
- With very long titles, or more than 150 unread stories, the oldest are still
  left out. The page says how many.
