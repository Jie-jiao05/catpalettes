# Moved unchanged from test/test.r.

test_that("colours are assigned to the correct categories", {
  colours <- select_palette(
    colours = c("#0072B2", "#E69F00"),
    categories = c("Dog", "Cat")
  )

  expect_named(colours, c("Dog", "Cat"))
  expect_equal(
    unname(grDevices::col2rgb(colours)),
    unname(grDevices::col2rgb(c("#0072B2", "#E69F00")))
  )
})
