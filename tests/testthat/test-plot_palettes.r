# Moved unchanged from test/test.r.

test_that("preview limits do not remove search candidates", {
  candidates <- find_palettes(n = 5)
  original <- candidates

  preview <- plot_palettes(candidates, max_palettes = 2)

  expect_no_error(ggplot2::ggplot_build(preview))
  expect_equal(length(unique(preview$data$palette)), 2L)
  expect_identical(candidates, original)
})
