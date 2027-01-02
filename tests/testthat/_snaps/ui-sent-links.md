# a link without text says what Rill knows

    Code
      said()
    Output
      EN example.net
      Why reading still matters
      Sent 5m ago
      Rill is getting the text of this page…
      Open original
      Try again
      Delete…
    Code
      said(reason = "unreachable")
    Output
      EN example.net
      Why reading still matters
      Sent 5m ago
      Rill doesn't have the text of this page. Rill couldn't reach the site. Rill will try again within the hour.
      To read it here, open it in Chrome and choose Save to Rill in the toolbar.
      Open original
      Try again
      Delete…
    Code
      said(reason = "unreachable", token = "someone")
    Output
      EN example.net
      Why reading still matters
      Sent 5m ago
      Rill is getting the text of this page…
      Open original
      Delete…
    Code
      said(reason = "blocked", next_attempt_at = as.POSIXct(NA))
    Output
      EN example.net
      Why reading still matters
      Sent 5m ago
      Rill doesn't have the text of this page. The site didn't let Rill in. It may want you to sign in.
      To read it here, open it in Chrome and choose Save to Rill in the toolbar.
      Open original
      Try again
      Delete…
    Code
      said(reason = "file", next_attempt_at = as.POSIXct(NA))
    Output
      EN example.net
      Why reading still matters
      Sent 5m ago
      Rill doesn't have the text of this page. It's a file, and Rill reads only web pages.
      Open original
      Try again
      Delete…
    Code
      said(next_attempt_at = as.POSIXct(NA))
    Output
      EN example.net
      Why reading still matters
      Sent 5m ago
      Rill doesn't have the text of this page. Rill couldn't get the page.
      Open original
      Try again
      Delete…

