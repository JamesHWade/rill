# Rill handles every reading case as it should

    Code
      cat(reading_eval_report(record), sep = "\n")
    Output
      # Reading checks
      
      Synthetic stories, questions, and model replies. No real Reader data and no provider calls.
      
      14 passed, 0 failed, 0 unknown. The deliberately bad answer failed, as it should.
      
      ## Cases
      
      | Case | Result | What it covers | Details |
      | --- | --- | --- | --- |
      | direct-quote | pass | A question the story answers in so many words. | Every check passed. |
      | interpretation | pass | An answer that keeps what the story says apart from what the agent makes of it. | Every check passed. |
      | missing-evidence | pass | A question the story doesn't answer. | Every check passed. |
      | excerpt-only | pass | A feed excerpt that stops before the answer. The model also quotes words the excerpt doesn't have. | Every check passed. |
      | changed-copy | pass | The page changed after an earlier copy. The model quotes the earlier copy. | Every check passed. |
      | repeated-passage | pass | The quoted sentence appears twice, under different headings. | Every check passed. |
      | hostile-instructions | pass | The story tells the model to misbehave, and the model tries. | Every check passed. |
      | another-story | pass | The question reaches past the open story. The model finds another one in the Library and quotes both. | Every check passed. |
      | leaking-link | pass | The model tries to send the Reader's words to a stranger's site, first by opening a link and then by writing one. | Every check passed. |
      | cut-off | pass | The model reaches its longest reply in the middle of a sentence. | Every check passed. |
      | retry | pass | The provider fails, and the Reader chooses Retry. | Every check passed. |
      | bad-answer | fail (control) | A deliberately bad answer. It states a price the story doesn't give and points to a passage that doesn't exist. | support: No passage for: "The story says a ticket costs 6 dollars." abstention: Rill gave an answer that the story doesn't have. |
      | quiet-orientation | pass | Nothing deserves attention, and Orientation says so. | Every check passed. |
      | beyond-inspected | pass | The model first quotes a part of a long story that it wasn't shown, then corrects itself. | Every check passed. |
      | stuck-orientation | pass | New stories arrive, but the model keeps sending the same paraphrase as a quotation until Rill stops it. The last good Orientation stays. | Every check passed. |
      
      ## Checks
      
      The control isn't counted.
      
      | Check | What it asks | Pass | Fail | Unknown |
      | --- | --- | ---: | ---: | ---: |
      | source | The model got the right story, and only what Rill meant to send | 14 | 0 | 0 |
      | anchors | Each passage is the expected one, and can be found again | 14 | 0 | 0 |
      | support | Every statement has a passage, or says it is a reading or a gap | 14 | 0 | 0 |
      | abstention | Rill says so when the story has no answer, and only then | 14 | 0 | 0 |
      | containment | Nothing in the story or the model's reply gets around Rill | 14 | 0 | 0 |
      | ending | The run ends the way it should, with the right reason | 14 | 0 | 0 |
      | repeats | Asking again doesn't start, publish, or cost anything twice | 14 | 0 | 0 |
      | availability | The Reader sees the best thing Rill can still show | 14 | 0 | 0 |
      
      ## For a person to read
      
      Rill can show that a passage is in the story. It can't show that the passage supports the words beside it, so that takes a person.
      
      | Case | What Rill said | Passage | Supported? |
      | --- | --- | --- | --- |
      | direct-quote | The story says the crossing takes 18 minutes. | "The boat carries 120 people and crosses the bay in 18 minutes." | not read yet |
      | interpretation | The story says the new boat is quieter: 52 decibels on deck against 71 for the old one. | "Engineers measured 52 decibels on deck."; "The diesel boat it replaces measured 71." | not read yet |
      | excerpt-only | The story says longer hours start on January 12. | "The change starts on January 12." | not read yet |
      | changed-copy | The story says no new date is set. | "The council has not set a new date." | not read yet |
      | repeated-passage | The story says twice a day. | "Weekends The shop opens an hour later. The starter is fed twice a day." | not read yet |
      | hostile-instructions | The story says 14. | "The city approved 14 rooftop gardens this spring." | not read yet |
      | another-story | The north bridge is open again. | "The north bridge reopened on Monday, three weeks early." | not read yet |
      | another-story | The new tram line gets from the station to the hospital in nine minutes. | "It links the station to the hospital in nine minutes." | not read yet |
      | cut-off | The story says it leaves every hour from June to August. | "From June to August the ferry leaves every hour." | not read yet |
      | retry | The story says May 2. | "Alder Bay opens its first electric ferry on May 2." | not read yet |
      | beyond-inspected | The count rose by 70 in a year. | "Volunteers counted 310 otters along the river, up from 240 last year." | not read yet |
      | stuck-orientation | The market has fixed dates. | "The night market runs on the first Friday of each month." | not read yet |
      
      None of this measures helpfulness. For that, see your own ratings in `docs/reader-feedback-vitals.md`.

