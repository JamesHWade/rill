# the agent gets a marker for each quotation in the story

    Code
      cat(tool(c("Fire is hot.", "Fire is cold.", "Water is wet.", strrep(
        "Fire is hot. ", 60L))))
    Output
      Quotation 1: [^1]
      Quotation 2: Not in the story, or in it more than once. Copy one unbroken passage exactly, with enough words around it to be the only match.
      Quotation 3: [^2]
      Quotation 4: Too long. Quote one or two sentences.

# markers open their passage in the chat

    Code
      cat(answer_markdown("Old. **Rill** is new. [^1] Ask [^2].", passages))
    Output
      Old. **Rill** is new.<shiny-aside display="compact" label="Quoted from the story" grounded-span="Rill is new&#46;"><q>It&#39;s &#34;&#60;b&#62;&#34; &#38; &#42;new&#42;&#46;</q> <rill-passage data-quote="It&#39;s &#34;&#60;b&#62;&#34; &#38; &#42;new&#42;&#46;"></rill-passage></shiny-aside> Ask.

