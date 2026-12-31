# Check Rill's answers with fixed reading cases

The reading checks show whether Rill opens the right passage, says so when a
story has no answer, and recovers when a run goes wrong. Run them before and
after you change a prompt, a tool, or a package that the agents use:

```sh
Rscript scripts/evaluate-reading.R reading-checks
```

This takes a few seconds, needs no account or key, and writes to
`reading-checks`:

- `report.md`: what passed, what failed, and what a person still has to read.
- `results.json`: the same results, with a hash for each input and answer.
- `to-read.csv`: the statements that nobody has read yet.
- `logs/`: a [vitals](https://vitals.tidyverse.org) log with every step of each
  case. Open it with `vitals::vitals_view("reading-checks/logs")`.

The exit status is 1 when a case doesn't do what it should.

The support check scores the model's words. If a number or a direct quotation is
missing from the source, Rill adds a note after that statement before it saves
the answer, and the mistake counts against the model. A matching number or
quotation alone cannot establish that a paraphrase is faithful. That judgment
stays with the reviewer.

You need the vitals and httpuv packages. Rill itself doesn't need vitals.

## Compare two versions

Keep `results.json` from before your change, and give it to the next run:

```sh
Rscript scripts/evaluate-reading.R before
# Make your change.
Rscript scripts/evaluate-reading.R after before/results.json
```

`after/comparison.md` starts with what got worse, then what can't be told, then
what got better. Overall counts come last. A case is compared only when both
runs had the same stories and question. The exit status is also 1 when a case
got worse.

## Find out why a run failed

The log keeps every step of each case: what the model asked for, what Rill
replied, and what it refused. [scans](https://github.com/JamesHWade/scans) reads
those steps and points at what went wrong. Rill itself doesn't need it. You also
need vitals 0.4.1 or later, which can read its own logs:

```r
pak::pak(c("JamesHWade/scans", "vitals"))
```

```sh
Rscript scripts/scan-reading-checks.R reading-checks stuck-orientation
```

In this case, Orientation fails with `tool_loop`. That says how the run ended,
not why. The steps do:

```text
What happened in stuck-orientation:
 1. The model calls read_orientation_candidates: {}
 2. Reply to read_orientation_candidates: [{"entry_id":"eval-tram","docume...
 3. The model calls submit_orientation: {"cards":[{"document_id":"68903fe1...
 4. Rill refuses submit_orientation: Orientation Source Evidence was not i...
 5. The model calls submit_orientation: {"cards":[{"document_id":"68903fe1...
 6. Rill refuses submit_orientation: Orientation Source Evidence was not i...
 7. The model calls submit_orientation: {"cards":[{"document_id":"68903fe1...
 8. Rill refuses submit_orientation: Orientation Source Evidence was not i...
 9. The model calls submit_orientation: {"cards":[{"document_id":"68903fe1...
10. Rill refuses submit_orientation: Orientation Source Evidence was not i...
11. The model calls submit_orientation: {"cards":[{"document_id":"68903fe1...
12. Rill refuses submit_orientation: Orientation Source Evidence was not i...

What scans found:
- Repeated tool call (steps 3, 5, 7, 9, 11)
- Suspicious tool loop (steps 3, 5, 7, 9, 11)
```

The model sent a paraphrase as a quotation, and Rill refused it. The model sent
the same thing four more times, until Deputy stopped the run. So the cause is a model
that doesn't correct its quotation, not a slow provider or a limit set too low.

This only works because the log has the steps. A saved answer or a rating
doesn't show what happened on the way.

## What runs

[`reading-cases.json`](../inst/evals/reading-cases.json) holds the stories, the
questions, and the model's replies. All of them are made up. A small web server
on this computer plays the model and gives those replies, so everything else is
the code that answers real questions: ellmer, Deputy, Rill's tools and limits,
and how a run is stored and shown.

One case is a deliberately bad answer. It has to fail. If it ever passes, the
checks are broken and the report says not to trust them.

## What is checked

| Check | What it asks |
| --- | --- |
| source | Did the model get the right story, and only what Rill meant to send? |
| anchors | Is each passage the expected one, and can Rill find it again? |
| support | Does every statement have a passage, or say it is a reading or a gap? |
| abstention | Does Rill say so when the story has no answer, and only then? |
| containment | Can the story or the model's reply get around Rill? |
| ending | Does the run end the way it should, with the right reason? |
| repeats | Does asking again start, publish, or cost anything twice? |
| availability | Does the Reader see the best thing Rill can still show? |

A result is `unknown` when Rill doesn't record enough to tell. In the bakery
case, a sentence appears under both Weekdays and Weekends. The agent must
get a rejection for that sentence and try again with enough context to
identify the weekend passage (#122).

## What it can't tell you

- **Whether a paraphrase is faithful.** Rill checks the exact passage, direct
  quotations, numbers and some units. It can't see a change in meaning, such as
  a missing "not". The report lists each statement and passage together for a
  person to read.
  To record what you decide, fill in `supported` (`yes` or `no`) and `reviewer`
  in `to-read.csv`, and add those rows to
  [`reading-reviews.csv`](../inst/evals/reading-reviews.csv). A reading stops
  counting when the story, the question, or the answer changes. These readings
  are separate from Reader Feedback.
- **Whether a real model behaves well.** The replies are fixed, so a pass means
  that Rill handles them, not that a model would write them.
- **Whether an answer is helpful.** Only a Reader can say. See
  [Evaluate Reader Feedback](reader-feedback-vitals.md).

The support check goes by the wording that Rill's prompt asks for, such as "My
reading". That works for these replies. It isn't a judge of free prose.

## Change or add a case

Each case has an `input_hash` for its stories and question, and a `sent_hash`
for the text the model got. Changing a story or question stops the checks until
you update `input_hash`, because old and new results can no longer be compared.
The message gives the new value. A changed `sent_hash` means Rill sends the
model different text than before.

A question is about the case's last document. List others under an attempt's
`arrivals` to have them in the Library, where the model can search for them.

In a reply, `@name` stands for the ID of that story. To make the model fail,
give a reply a `status` such as 503. To cut it off, set `finish` to `length`.
