---
status: accepted
---

# Keep an Orientation the Reader has started

Rill replaced an Orientation whenever a check finished, whether or not the Reader
was halfway through it. Three stories could arrive during the first pick, and the
other two would be gone when they came back.

Opening a pick or turning one down now starts an Orientation. Until then, each
check replaces it. After that:

- Rill doesn't check by itself while picks are left, for up to 18 hours since the
  Reader last opened or turned one down. Once every pick is finished, it waits an
  hour, which covers the last story and what the Reader says about the picks.
- **Look again** still works at any time. The page says how many stories have
  arrived and offers it.
- When the Reader starts an Orientation while a check is already running, the new
  picks wait behind **Show the new picks**. They come by themselves when the hold
  is over and the Reader is on the Orientation page.

Starting isn't User Engagement. It decides only when Rill replaces a page. Rill
doesn't tell the model about it, and it says nothing about what the Reader likes.

## What counts

Rill works it out from Reading History and the dismissals in the Orientation,
instead of storing a flag. A story opened from the queue doesn't count, even when
it's also a pick, because the Reader wasn't working through the picks. Taking a
dismissal back undoes it.

## Considered options

- **Replace only the picks that aren't finished.** The three picks answer one
  question. New ones beside old ones would answer two.
- **Keep an Orientation until every pick is finished.** One pick nobody wants
  would stop all later ones.
- **Hold for a whole day.** A Reader who opens Rill every morning would find
  yesterday's picks. Eighteen hours covers an evening and a night.
- **Always make new picks wait.** A Reader who asks for more and then waits for it
  would have to ask twice.
- **Keep a list of past Orientations.** What was read is in Reading History. A
  list of picks the Reader passed over is one more thing to get through.

## Consequences

- A Reader who leaves one pick open all day gets no new ones unless they ask. The
  page says so once something has arrived.
- The waiting Orientation sits in the same record as the current one. Dismissals
  carry over when it takes its place. New picks that were read from the queue in
  the meantime drop out, and if none are left, the current one stays.
