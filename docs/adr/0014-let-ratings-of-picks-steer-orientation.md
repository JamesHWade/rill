---
status: accepted
---

# Let ratings of picks steer the next Orientation

At the end of a story Rill picked, the Reader can ask for more or less like it.
They can also mark one of Rill's notes as not useful. These are Reader Feedback,
kept and withdrawn like any other rating. They differ in one way: the next
Orientation request carries recent ones as a hint.

[ADR 0010](0010-retain-rated-outputs-as-private-feedback.md) rules out automatic
learning from ratings. That still holds for ratings of Ask Rill answers, which
are for review. ([ADR 0022](0022-let-the-reader-say-how-an-orientation-did.md)
later let what the Reader says about a whole Orientation count too.) A control that says "More like
this" promises to do something, so it has to.

The hint is small and plain:

- up to 12 rated picks, as a title, a source, and which way the Reader leaned
- up to 6 notes marked not useful
- only ratings from the last 60 days

The request calls them untrusted data about taste. They break ties between
stories that deserve attention about equally. They never remove a story from
the candidates, score one, or start an update. Nothing the Reader does
passively counts, and neither does **Not for me**, which only sets a pick aside.

The page says what a rating does, and which provider will see it, where the
Reader makes it. The confirmation that turns Orientation on says so too. The
reasons and comments a Reader adds to a rating of a pick are never sent.

Each Agent Run records the identifiers of the ratings it was given, so a
surprising pick can be traced to them.

## Considered options

- **Keep ratings for review only.** This is simpler, but "less like this" would
  be a button that does nothing.
- **Rank candidates by a score learned from ratings.** Orientation is an
  editorial selection with a stated reason for each pick. A score would turn it
  into a recommendation feed and hide why a story appeared.
- **Save each rating as Reader Memory.** Memory is a preference the Reader
  confirmed in words. One tap on one story isn't that.
- **Learn from what the Reader opens or skips.** Opening and scrolling aren't
  User Engagement, and nobody chose to send them.

## Consequences

- Rating a pick sends a story's title to the provider again, after the story
  has left the unread list.
- Withdrawing a rating stops its use from the next update on. It can't recall
  what an earlier request carried.
- Taste can narrow what Rill picks. The 60-day limit and the instruction to
  still pick what matters more keep that in check.
