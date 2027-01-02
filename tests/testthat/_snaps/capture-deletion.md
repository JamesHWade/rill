# the dialog names what goes with a page

    Code
      said()
    Output
      Delete this page?
      <Tides>
      It leaves your Library, with the text you saved.
      You can't undo this.
      Cancel
      Delete page
    Code
      said(document_ids = c("one", "two"), highlight_ids = c("a", "b", "c"),
      noted_ids = "a", passage_ids = "p", question_ids = c("q", "r"))
    Output
      Delete this page?
      <Tides>
      It leaves your Library, with the 2 copies you saved.
      This goes too:
      3 highlights, with 1 note
      2 questions to Ask Rill about this page or answered with it
      1 passage link. Citations in your notes won't open here any more.
      You can't undo this.
      Cancel
      Delete page
    Code
      said(stays = TRUE, highlight_ids = "a", noted_ids = "a")
    Output
      Delete your copy?
      <Tides>
      The story stays in its feed, and you'll read Rill's copy instead.
      This goes too:
      1 highlight, with its note
      You can't undo this.
      Cancel
      Delete copy
    Code
      said(document_ids = character(), sent_link = TRUE)
    Output
      Delete this link?
      <Tides>
      It leaves your Library.
      You can't undo this.
      Cancel
      Delete link

