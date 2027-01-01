---
status: accepted
---

# Keep the Orientation page still while the Reader is on it

Rill draws the Orientation page again whenever the Library changes: stories arrive,
one is read on another device, a check starts or ends. Each time, a line over the
picks could come or go and push them down, a passage the Reader had opened closed
again, and a finished check could put other picks under their eyes.

Nothing on the page now moves unless the Reader asks for it:

- After each drawing, the first pick on the screen is back where it was. Whatever
  was open stays open. On a wide screen, the line over the picks has room of its
  own.
- While someone is on the page, new picks wait behind **Show the new picks**, as
  they do for an Orientation that was started
  ([ADR 0029](0029-keep-an-orientation-the-reader-has-started.md)). Rill doesn't
  start a check by itself either. Both happen once nobody is on the page.
- Other picks start from the top of the page.

Someone is on the page when it's on screen, its tab is showing, and they have moved
the pointer, scrolled, touched it, or pressed a key in the last two minutes. On a
phone, the page isn't on screen while the stories or the Library cover it. It
counts for every session of the Reader in this process, so a browser left open on
a desk doesn't change the picks on a phone. When the last of them leaves the page or
closes Rill, the others catch up. Rill keeps this in memory only, and it says
nothing about what the Reader likes.

## Considered options

- **Wait only when the Reader has scrolled.** All three picks fit on a large screen,
  so most Readers there never scroll.
- **Count being on the page as starting the Orientation.** A look at the page would
  then keep the same picks for 18 hours.
- **Change only the parts of the page that differ.** It would need a second way to
  draw the page, and a new line would still push the picks down.

## Consequences

- A Reader who opens Rill and stays on the page sees a button when the check is
  done, and not the new picks themselves.
- When Rill runs in more than one process, a check in one doesn't know about a
  Reader in another.
