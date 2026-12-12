# Moved unchanged from test/test.r.

test_that("assessment reports low separation without changing colours", {
  colours <- c(Dog = "#777777", Cat = "#777777")
  original <- colours

  assessment <- assess_palette(
    colours, views = "original", threshold = 10
  )

  expect_equal(assessment$min_delta_e, 0)
  expect_false(assessment$meets_threshold)
  expect_identical(colours, original)
})
