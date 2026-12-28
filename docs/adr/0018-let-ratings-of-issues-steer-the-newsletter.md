---
status: accepted
---

# Let ratings of issues steer the newsletter

At the end of an issue, Rill asks **Did you enjoy this one?** The Reader can
answer **More like this** or **Less like this**. The answer is Reader Feedback,
kept, reviewed and withdrawn like any other rating. As with ratings of picks
([ADR 0014](0014-let-ratings-of-picks-steer-orientation.md)), it also does
something. This is the second exception to
[ADR 0010](0010-retain-rated-outputs-as-private-feedback.md).

One answer has two effects:

- **The writer.** The writer who has waited longest comes next. Waiting counts
  double for a writer whose latest rating was more, and half for one whose
  latest was less. With one liked writer, that's a return after about three
  weeks instead of six. With one disliked, it's about ten. Every writer still
  gets a turn, and liking all of them is the same as liking none.
- **The stories.** The request that picks stories carries up to 8 issues rated in
  the last 60 days: each one's title, the titles of the stories in it, and which
  way the Reader leaned. It calls them untrusted data about taste, for choosing
  between stories that would serve about equally well. The writer and the editor
  don't see them.

The page says both next to the buttons, and names the provider that will see the
titles. The page that turns the newsletter on lists them too. Reasons and
comments are never sent. Without recent ratings, the request is the same as
before.

Each Agent Run records the identifiers of the ratings it was given.

## Considered options

- **Change only the writer.** Nothing more would leave the computer. The Reader
  chose to have ratings count for the stories as well.
- **Ask about the writer and the stories separately.** Two questions after a
  long read is one too many, and a Reader rarely separates them.
- **Drop a writer who is rated down.** One weak week of stories shouldn't end a
  form for good, and there'd have to be a way to bring it back.
- **Rate each story in an issue.** The issue is what the Reader read. They can
  rate a story when they open it from Orientation.

## Consequences

- One rating covers both, so a good writer in a dull week can be sent the wrong
  way. The next rating of that writer replaces it.
- Rating an issue sends the titles of its stories to the provider again.
- Withdrawing a rating stops its use from the next issue on. It can't recall what
  an earlier request carried.
