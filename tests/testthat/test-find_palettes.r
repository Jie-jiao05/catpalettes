vet_patients_raw <- local({
  utils::data("vet_patients_raw", package = "catpalettes", envir = environment())
  vet_patients_raw
})

catalogue <- as.data.frame(paletteer::palettes_d_names)


# ---- n interface (moved from test/test.r) ------------------------------------

test_that("search returns all eligible palettes", {
  candidates <- find_palettes(n = 15)

  eligible <- catalogue[catalogue$length >= 15, ]

  expect_setequal(
    candidates$palette_id,
    paste(eligible$package, eligible$palette, sep = "::")
  )
  expect_true(all(candidates$n_available >= 15))
})

test_that("n must be a positive whole number", {
  expect_error(find_palettes(n = 0), "positive whole number")
  expect_error(find_palettes(n = 2.5), "positive whole number")
  expect_error(find_palettes(n = NA), "positive whole number")
})


# ---- output shape ------------------------------------------------------------

test_that("results have the documented columns, sorted by palette_id", {
  candidates <- find_palettes(n = 5)

  expect_named(candidates, c("palette_id", "n_available", "type", "n_selected"))
  expect_identical(candidates$palette_id, sort(candidates$palette_id, method = "radix"))
  expect_true(all(candidates$n_selected == 5L))
  expect_identical(rownames(candidates), as.character(seq_len(nrow(candidates))))
})

test_that("type filters to one palette type", {
  candidates <- find_palettes(n = 5, type = "qualitative")

  expect_gt(nrow(candidates), 0)
  expect_true(all(candidates$type == "qualitative"))
  expect_error(find_palettes(n = 5, type = "rainbow"), "catalogue type")
})

test_that("asking for more colours than any palette has gives a message", {
  too_many <- max(catalogue$length) + 1
  expect_message(result <- find_palettes(n = too_many), "No discrete palettes")
  expect_identical(nrow(result), 0L)
})


# ---- data interface ----------------------------------------------------------

test_that("data + categories counts distinct non-missing values, same as n", {
  # vet_patients_raw has 20 missing species; find_palettes() drops them.
  n_species <- length(unique(stats::na.omit(vet_patients_raw$species)))
  dropped <- "Dropped 20 of 1000 rows with missing values \\(species: 20\\)"

  expect_message(
    from_data <- find_palettes(data = vet_patients_raw, categories = "species"),
    dropped
  )
  expect_identical(from_data, find_palettes(n = n_species))

  expect_message(
    from_data <- find_palettes(data = vet_patients_raw, categories = "species", type = "qualitative"),
    dropped
  )
  expect_identical(from_data, find_palettes(n = n_species, type = "qualitative"))
})

test_that("data mode counts observed values only, ignoring unused factor levels", {
  d <- data.frame(g = factor(c("a", "b", "b"), levels = c("a", "b", "c", "d")))

  result <- find_palettes(data = d, categories = "g")
  expect_true(all(result$n_selected == 2L))
})

test_that("data mode drops rows with missing categories and says so", {
  d <- data.frame(g = c("a", "b", NA, "c", NA))

  expect_message(
    result <- find_palettes(data = d, categories = "g"),
    "Dropped 2 of 5 rows with missing values \\(g: 2\\)"
  )
  expect_true(all(result$n_selected == 3L))
})

test_that("invalid argument combinations are rejected", {
  expect_error(
    find_palettes(data = vet_patients_raw, categories = "species", n = 5),
    "not both"
  )
  expect_error(find_palettes(categories = "species"), "data must also be supplied")
  expect_error(find_palettes(), "Supply n, or data and categories")
  expect_error(find_palettes(data = vet_patients_raw), "name of one column")
  expect_error(find_palettes(data = vet_patients_raw, categories = "colour"), "name of one column")
  expect_error(
    find_palettes(data = vet_patients_raw, categories = c("species", "breed")),
    "name of one column"
  )
  expect_error(find_palettes(data = list(a = 1), categories = "a"), "data frame")
})

test_that("rows that are all missing stop with an error", {
  d <- data.frame(g = c(NA, NA))
  expect_error(
    expect_message(find_palettes(data = d, categories = "g"), "Dropped 2 of 2 rows"),
    "No rows remain"
  )
})
