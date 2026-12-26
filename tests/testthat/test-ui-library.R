testthat::test_that("Manage feeds lists problems first and preserves Subscription details", {
  feeds <- data.frame(
    feed_id = c("inactive", "healthy", "gone", "failed"),
    title = c("Art", "Books", "Zoology", "Cooking"),
    status = c("inactive", "active", "active", "active"),
    poll_status = c("failed", "sample", "gone", "failed")
  )
  feeds$groups <- list("Archive", character(), "Nature", c("Food", "Home"))
  testthat::expect_identical(
    feed_manager_choices(feeds),
    c(
      "Choose a feed" = "",
      "Needs attention \u00b7 Cooking \u00b7 Food, Home" = "failed",
      "Needs attention \u00b7 Zoology \u00b7 Nature" = "gone",
      "Books \u00b7 Ungrouped" = "healthy",
      "Unsubscribed \u00b7 Art \u00b7 Archive" = "inactive"
    )
  )
  testthat::expect_identical(
    feed_manager_choices(feeds[0, ]),
    c("Choose a feed" = "")
  )
})
