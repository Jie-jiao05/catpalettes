# Moved unchanged from test/test.r.

test_that("grayscale previews display every category", {
  colours <- c(A = "#0072B2", B = "#0072B2", C = "#E69F00")

  preview <- plot_palette(
    colours,
    views = c("original", "grayscale")
  )

  expect_no_error(ggplot2::ggplot_build(preview))

  gray_rows <- preview$data[
    preview$data$view == "grayscale", , drop = FALSE
  ]

  expect_equal(nrow(gray_rows), length(colours))
  expect_setequal(as.character(gray_rows$category), names(colours))

  # True grayscale has equal red, green and blue channel values.
  rgb <- grDevices::col2rgb(gray_rows$colour)
  expect_equal(unname(rgb[1, ]), unname(rgb[2, ]))
  expect_equal(unname(rgb[2, ]), unname(rgb[3, ]))
})
