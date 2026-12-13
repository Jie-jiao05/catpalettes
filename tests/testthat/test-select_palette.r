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


# ---- data interface ----------------------------------------------------------

test_that("data + categories uses observed values in factor level order", {
  d <- data.frame(g = factor(c("b", "a", "b"), levels = c("a", "b", "c")))

  colours <- select_palette(d, colours = c("red", "blue", "green"), categories = "g")
  expect_identical(
    colours,
    select_palette(colours = c("red", "blue", "green"), categories = c("a", "b"))
  )
})

test_that("data mode drops rows with missing categories and says so", {
  d <- data.frame(g = c("a", "b", NA, "c", NA))

  expect_message(
    colours <- select_palette(d, colours = c("red", "blue", "green"), categories = "g"),
    "Dropped 2 of 5 rows with missing values \\(g: 2\\)"
  )
  expect_named(colours, c("a", "b", "c"))
})

test_that("data mode matches find_palettes() on vet_patients_raw", {
  utils::data("vet_patients_raw", package = "catpalettes", envir = environment())
  dropped <- "Dropped 20 of 1000 rows with missing values \\(species: 20\\)"

  expect_message(
    colours <- select_palette(vet_patients_raw, palette = "RColorBrewer::Set2",
                              categories = "species"),
    dropped
  )
  expect_named(colours, levels(vet_patients_raw$species))

  expect_message(
    candidates <- find_palettes(data = vet_patients_raw, categories = "species"),
    dropped
  )
  expect_identical(length(colours), candidates$n_selected[1])
})

test_that("vector categories still reject missing names", {
  expect_error(
    select_palette(colours = c("red", "blue"), categories = c("a", NA)),
    "non-missing"
  )
})

test_that("data mode rejects invalid column names", {
  d <- data.frame(g = c("a", "b"))
  expect_error(select_palette(d, colours = c("red", "blue")), "name of one column")
  expect_error(
    select_palette(d, colours = c("red", "blue"), categories = "h"),
    "name of one column"
  )
})
