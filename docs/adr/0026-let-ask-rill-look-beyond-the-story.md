---
status: accepted
---

# Let Ask Rill look beyond the open story

A question about a story often reaches past it: what else have I read about this,
what does that term mean, did it happen in the end. Ask Rill saw one Document and
was told to use nothing else, so it could only say that the story didn't answer.

Asking a question now opens the Reader's Library and, unless the installation
turns it off, the public web. The agent starts from the open story and looks
further when the question needs it. It can:

- search the Library by words, and by view, such as Starred or This week
- read any story there, in parts when it's long
- search the Reader's Highlights and Notes
- open a link from something it has read, or one the Reader wrote
- use the provider's own web search, when the provider has one

Each of these only reads. Looking at a story doesn't mark it read or add to
Reading History ([ADR 0004](0004-authorize-agent-outcomes-at-the-rill-boundary.md)).

## Where a statement comes from

Every passage is still looked up before an answer can use it, now in everything
the agent read for that answer. A passage from another story names the story and
opens it there. One from a web page links to the page. A web search returns no
text that Rill can check, so what comes from it carries a link to a page the
search found instead. Any other link, such as one copied from a story, doesn't
count as a source.

The agent may also say what it knows by itself, such as what a term means. It has
to start that with "Background:", the way its own Interpretation starts with "My
reading". Rill can't check either one.

## Private words and strangers' pages

An agent that reads private Notes, pages written by strangers, and the web can be
talked into carrying the first to the last. Rill doesn't rely on the prompt to
prevent it:

- The agent names a story by the number Rill gave it, and can open only an
  address that was already in something it read.
- A link in an answer works only when Rill has seen the address. Any other is
  shown as plain text. Images never load.
- An answer can open at most six links. Rill fetches each one the way it fetches
  a link preview: without the Reader's sign-ins, and never from a private or
  local address, even after a redirect.
- OpenAI's web search answers from pages OpenAI already has, so no site sees the
  search.

A search query still goes to the provider, which has the question and anything
else the agent read. A provider may pass it to a search company. The pages it
finds don't see it, so a hostile story can't use one to send words to its author.
Turning off the web for an installation turns this off too.

## Consent

Ask Rill now sends more than the Reader agreed to before: parts of other stories,
their reading state, and Highlights and Notes on them. Consent therefore covers a
Data Destination and what may go there. Rill asks again once. The dialog also says
that the provider may pass its search words on.

A model on the same computer as Rill still needs no consent when the web is off,
because nothing leaves. With the web on, Rill asks: opening a page tells its site
about the visit.

## Considered options

- **Search the Library before each question and send the matches along.** It costs
  the same for every question, including the many that the story answers, and it
  can't follow what turns up.
- **A separate switch for the Library and for the web.** Most Readers would have
  to decide three times before a first question. One dialog says all of it, and
  whoever runs Rill can turn the web off.
- **Ask before each search or link.** These only read, and a Reader who has to
  approve each step waits longer for less.
- **Make the agent name the story each quotation is from.** When two stories have
  the same sentence, Rill credits the open one, and the words are right either
  way. A source to name is one more thing to get wrong, and a wrong one would cost
  the Reader a good citation.
- **Keep the agent from using what it knows.** It then refuses to say what an
  abbreviation means. A label tells the Reader more than a refusal.
- **Let the agent star, save, or highlight.** The Reader does that with one key.
  An agent that changes the Library also needs previews and receipts.

## Consequences

- An answer can rest on a Capture other than the story it's about. Deleting the
  Capture also deletes the answers that quote it, wherever they are
  ([ADR 0025](0025-let-the-reader-delete-a-capture.md)). An answer that paraphrases
  it without a passage can't be found and stays.
- Rill checks a passage from another source once, before it saves the answer. When
  the Reader opens the answer again, Rill checks only passages from the open story.
- An answer takes longer and costs more when the agent looks further. The limits on
  time and estimated cost haven't changed.
- A web page can change after Rill quoted it. The answer keeps the words and the
  address.
