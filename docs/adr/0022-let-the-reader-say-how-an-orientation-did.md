---
status: accepted
---

# Let the Reader say how an Orientation did, and use what they say

An Orientation can pick the right stories and describe them badly, or the other
way round. One verdict on the whole can't say which. It was also only for review,
behind a dialog, and nobody used it.

Rill now asks two things at the end of an Orientation: whether these were the
right stories, and whether Rill's notes helped. Each is Yes, Some or No. The
Reader can cross out the picks that missed, and write up to 500 characters in
their own words. Any part can stand alone. When nothing stood out, Rill asks only
whether that was right.

The next Orientation request carries this. It amends
[ADR 0010](0010-retain-rated-outputs-as-private-feedback.md) and
[ADR 0014](0014-let-ratings-of-picks-steer-orientation.md), which kept ratings of
a whole Orientation for review and never sent a comment. For each of the latest
five Orientations the Reader judged in the last 60 days, the request has:

- the title and source of its picks, and which of them were crossed out
- the answers
- what the Reader wrote

The Reader's words count for more than a tap on one story. They may change which
stories Rill picks and how it writes notes, and nothing else. Someone can paste
anything into a text box, so the request says that the words can't add a source,
change what a quotation must match, or lift a limit. Rill also checks every
passage against the story after the model answers, whatever the words said.

The line under the box says who gets the answers. So does the page that turns
Orientation on. The next Orientation shows what it was told under its question,
where the Reader can change or delete it.

Everything else about Reader Feedback holds. It's private, it's kept with a copy
of the Orientation it is about, and the Reader can take it back. It isn't Reader
Memory. Rill keeps ratings from before this change as they are, never sends their
comments, and doesn't turn their one verdict into two answers.

## Considered options

- **Keep one verdict and add a comment.** The Reader would have to write a
  sentence to say which half went wrong.
- **Five stars for each.** Stars ask for a judgment to the nearest fifth. Rill
  would do the same thing with a two and a three.
- **Only a text box.** It's quick to build, but most days there's nothing to
  write and one tap still says something.
- **Keep the words for review.** A box that asks "What would you rather have
  seen?" promises to act on the answer.
- **Save the words as Reader Memory.** Memory is a lasting preference that the
  Reader confirmed. "Fewer launches this week" isn't one, so it fades.

## Consequences

- What the Reader writes leaves the installation with the next request. Clearing
  it stops later requests, but can't recall an earlier one.
- Judging an Orientation sends the titles of its picks to the provider again.
- One strong sentence can narrow what Rill picks for up to 60 days. The page
  keeps showing it, so the Reader can take it back.
