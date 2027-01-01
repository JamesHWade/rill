# the agent gets a marker for each quotation in the story

    Code
      cat(tool(c("Fire is hot.", "Fire is cold.", "Water is wet.", strrep(
        "Fire is hot. ", 60L))))
    Output
      Quotation 1: [^1]
      Quotation 2: Not in anything you have read. Copy one unbroken passage exactly, or leave the marker out.
      Quotation 3: [^2]
      Quotation 4: Too long. Quote one or two sentences.

# markers open their passage in the chat

    Code
      cat(answer_markdown("Old. **Rill** is new. [^1] Ask [^2].", passages))
    Output
      Old. **Rill** is new.<rill-passage data-number="1" data-kind="story" data-label="Quoted from the story" data-claim="Rill is new&#46;" data-quote="It&#39;s &#34;&#60;b&#62;&#34; &#38; &#42;new&#42;&#46;"></rill-passage> Ask.

