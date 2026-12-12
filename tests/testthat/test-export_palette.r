# Moved unchanged from test/test.r.

test_that("export preserves the colour mapping", {
  colours <- nest_palette(
    categories = c("Labrador", "Poodle"),
    groups = c("Dog", "Dog")
  )

  file <- tempfile(fileext = ".csv")
  export_palette(colours, file = file)
  saved <- read.csv(file)
  unlink(file)

  expect_equal(saved$category, names(colours))
  expect_equal(saved$group, c("Dog", "Dog"))
  expect_equal(
    unname(grDevices::col2rgb(saved$colour)),
    unname(grDevices::col2rgb(colours))
  )
})
