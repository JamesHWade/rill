# only Feeds the Reader has finished with are suggested

    Code
      writeLines(vapply(seq_len(nrow(review)), function(index) feed_review_reason(
        as.list(review[index, ])), character(1)))
    Output
      40 new stories in the last three months, none opened. You haven't opened one yet.
      9 new stories in the last three months, none opened. You last opened one in May 2026.
      5 new stories in the last three months, none opened. You last opened one in May 2026.
      The site says this feed is gone for good.
      Nothing new since October 2025.

