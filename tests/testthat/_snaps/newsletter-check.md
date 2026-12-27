# problems that block an issue are explained to the editor

    Code
      problems("No title here, though [a goat](S1).")
    Output
      [1] "It needs a title on the first line, after a single #, and then text."
    Code
      problems("# Goats\n\nNothing is linked.")
    Output
      [1] "It doesn't link to any of the stories."
    Code
      problems("# Goats\n\nA [goat](S1) and [a cow](S9) and [a site](example.com).")
    Output
      [1] "These links don't go to one of the stories: S9, example.com. Link to a story by its ID, such as [words](S3)."
    Code
      problems(
        "# Goats\n\nA [goat](S1) <b>ate</b> ![it](S1) at https://goat.example.")
    Output
      [1] "Take out the images, HTML and web addresses."
    Code
      problems("# Goats\n\nA [goat](S1) had “a great year”.")
    Output
      [1] "These words have quotation marks but aren't in any story exactly: “a great year”. Copy the exact words, or drop the marks."

# the editor hears about odd numbers and machine tells

    Code
      newsletter_check(text, newsletter_test_sources())
    Output
      $errors
      NULL
      
      $warnings
      [1] "These numbers aren't in the stories it links: 1200. Keep one only if it follows from numbers that are."               
      [2] "These read as machine-written: “—”, “quietly”, “isn't hunger, it's”. Rewrite them unless they're part of a quotation."
      

