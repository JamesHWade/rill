---
status: accepted
---

# Continue the stream under a pick

To read three picks, a Reader opened one, went back to Orientation for the next,
and did that again for the third. The button at the end of a story showed the
next pick's title, but nothing about why Rill chose it, so the page with all of
them was still the only place to decide.

A story opened from Orientation now has the rest of the stream under it: the next
pick first, with its passage, Rill's note and the same choices as on the page.
**Read** opens that story in its place, from the top. After the last one, the end
of the story is the end of the Orientation: what the Reader read and passed on,
the questions about the picks, the waiting picks or **Look again**, and the
topics.

The page with all of the picks is still there, at **All picks** in the toolbar. It
opens at the pick the Reader left.

## Rules

- The story comes first. Nothing sits beside it, and picks that were read aren't
  listed under it. The otter stays at the top of the stream until the Reader
  scrolls there.
- <kbd>J</kbd>, **Next** and a swipe open the same pick that the stream shows
  next. After the last one, <kbd>J</kbd> and **Next** go to the end of the story. A
  swipe goes back to Orientation, because the page has already turned.
- Scroll milestones and the stones in the toolbar measure the article, and not
  the stream under it. Otherwise finishing a story would look like stopping
  halfway.
- The stream is its own output. A new story arriving, or a pick folding away,
  never redraws the article.
- One heading names the page. The stream's heading is one level down, and each
  pick is a level below that.

## Keeping a place

A pick that was left halfway opens at the same passage. The browser tab keeps the
position, as a paragraph number in a copy that never changes. It holds none of the
story's text, and Rill doesn't send it to the server. **From the passage** still
wins over it. A story read to its end starts from the top again. Stories from the
queue don't keep a place: this is about going back and forth between picks.

## Considered options

- **All three stories on one long page.** It has no trips at all, but a Reader
  couldn't tell where a story ends, and opening Orientation would mark all three
  as read or need a new rule for what reading means.
- **Picks in a column beside the story.** They compete with the text, and there's
  no such column on a phone.
- **Stories that open inside their cards.** The stream would stretch to thousands
  of pixels, and notes, highlights and Ask Rill would need a second home.
- **Open the next story by itself at the end.** The Reader decides what to read.
  Opening a story also marks it as read.
- **A bigger button for the next pick.** It saves a click but still asks the
  Reader to choose by title alone.

## Consequences

- A phone no longer shows the row of stones above a story, which gives that row
  back to the text.
- Every redraw of the picks happens under a story too, so focus returns to the
  same button there, or to the stream's heading when the button has gone.
