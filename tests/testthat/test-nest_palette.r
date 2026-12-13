vet_patients_raw <- local({
  utils::data("vet_patients_raw", package = "catpalettes", envir = environment())
  vet_patients_raw
})

# Species colours used as parents throughout.
species_colours <- c(
  Dog = "#66C2A5", Cat = "#FC8D62", Rabbit = "#8DA0CB",
  Bird = "#E78AC3", Reptile = "#A6D854"
)

# Observed species-breed pairs, in factor order: the vector-mode equivalent
# of nest_palette(vet_patients_raw, "breed", "species"). vet_patients_raw has 20
# missing species and 30 missing breeds; nest_palette() drops those rows,
# so they are excluded here too.
vet_pairs <- unique(vet_patients_raw[c("species", "breed")])
vet_pairs <- vet_pairs[stats::complete.cases(vet_pairs), ]
vet_pairs <- vet_pairs[order(vet_pairs$species, vet_pairs$breed), ]

# "Mixed breed" occurs under Dog and Cat, so vector-mode calls need the same
# composite "species / breed" names that data mode produces.
vet_keys <- paste(vet_pairs$species, vet_pairs$breed, sep = " / ")

# Messages nest_palette() gives when it drops the incomplete vet_patients_raw rows.
dropped_both <- "Dropped 50 of 1000 rows with missing values \\(species: 20, breed: 30\\)"
dropped_breed <- "Dropped 30 of 1000 rows with missing values \\(breed: 30\\)"


# ---- vector interface (moved from test/test.r) -------------------------------

test_that("automatic grouped colours are valid and reproducible", {
  first <- nest_palette(
    categories = c("Labrador", "Poodle", "Siamese"),
    groups = c("Dog", "Dog", "Cat")
  )

  second <- nest_palette(
    categories = c("Labrador", "Poodle", "Siamese"),
    groups = c("Dog", "Dog", "Cat")
  )

  expect_named(first, c("Labrador", "Poodle", "Siamese"))
  expect_false(anyNA(first))
  expect_no_error(grDevices::col2rgb(first))
  expect_identical(first, second)
  expect_equal(
    unname(attr(first, "groups")),
    c("Dog", "Dog", "Cat")
  )
})

test_that("nesting uses the supplied parent mapping", {
  colours <- nest_palette(
    parent = c(Dog = "#0072B2", Cat = "#E69F00"),
    categories = c("Labrador", "Poodle", "Siamese"),
    groups = c("Dog", "Dog", "Cat")
  )

  expect_named(colours, c("Labrador", "Poodle", "Siamese"))
  expect_no_error(grDevices::col2rgb(colours))
  expect_equal(
    unname(grDevices::col2rgb(colours["Siamese"])),
    unname(grDevices::col2rgb("#E69F00"))
  )

  report <- attr(colours, "report")
  expect_setequal(report$group, c("Dog", "Cat"))
  expect_false(anyNA(report$method))
})

test_that("invalid inputs are rejected", {
  expect_error(
    nest_palette(
      categories = c("Labrador", "Poodle"),
      groups = "Dog"
    ),
    "one non-empty group"
  )

  expect_error(
    nest_palette(
      parent = c(Dog = "#0072B2"),
      categories = "Siamese",
      groups = "Cat"
    ),
    "covering every group"
  )
})


# ---- group and argument validation -------------------------------------------

test_that("missing or empty group names are rejected, with or without parent", {
  expect_error(
    nest_palette(categories = c("a", "b"), groups = c("A", "")),
    "one non-empty group"
  )
  expect_error(
    nest_palette(parent = c(A = "red"), categories = c("a", "b"), groups = c("A", NA)),
    "one non-empty group"
  )
})

test_that("luminance must be two ordered values in [0, 100]", {
  expect_error(
    nest_palette(categories = c("a", "b"), groups = c("A", "A"), luminance = c(80, 20)),
    "luminance must be"
  )
  expect_error(
    nest_palette(
      parent = c(A = "red"), categories = c("a", "b"), groups = c("A", "A"),
      luminance = c(-5, 50)
    ),
    "luminance must be"
  )
})

test_that("parent-only and generation-only settings cannot be mixed", {
  expect_error(
    nest_palette(categories = c("a", "b"), groups = c("A", "A"), max_delta_e = 5),
    "require parent"
  )
  expect_error(
    nest_palette(
      parent = c(A = "red"), categories = c("a", "b"), groups = c("A", "A"),
      chroma = 30
    ),
    "only when parent is omitted"
  )
})

test_that("passing NULL defaults explicitly works (e.g. from a wrapper)", {
  wrapper <- function(parent = NULL, chroma = NULL, max_delta_e = NULL) {
    nest_palette(
      categories = c("a", "b"), groups = c("A", "A"),
      parent = parent, chroma = chroma, max_delta_e = max_delta_e
    )
  }
  expect_no_error(wrapper())
  expect_no_error(wrapper(parent = c(A = "#08519C")))
})


# ---- parent matching against the precomputed catalogue -----------------------

test_that("parent matching reports a valid method for every group", {
  colours <- nest_palette(
    parent = species_colours,
    categories = vet_keys,
    groups = as.character(vet_pairs$species)
  )
  report <- attr(colours, "report")

  expect_identical(report$group, names(species_colours))
  expect_true(all(report$method %in% c(
    "parent colour", "dynamic palette", "discrete palette",
    "generated (parent hue + chroma)"
  )))
  matched <- report$method %in% c("dynamic palette", "discrete palette")
  expect_true(all(report$delta_e[matched] <= 10))
  expect_false(anyNA(report$palette_id[matched]))
  expect_identical(report$n, as.integer(table(vet_pairs$species)[report$group]))
})

test_that("a stricter max_delta_e falls back to generated shades", {
  colours <- nest_palette(
    parent = species_colours,
    categories = vet_keys,
    groups = as.character(vet_pairs$species),
    max_delta_e = 0
  )
  report <- attr(colours, "report")
  expect_true(all(report$method == "generated (parent hue + chroma)"))
})

test_that("restricting sources only uses palettes from that source", {
  colours <- nest_palette(
    parent = species_colours,
    categories = vet_keys,
    groups = as.character(vet_pairs$species),
    sources = "discrete"
  )
  expect_false(any(attr(colours, "report")$method == "dynamic palette"))
})

test_that("a non-white background still returns valid colours", {
  colours <- nest_palette(
    parent = c(A = "#08519C", B = "#FF000080"),
    categories = paste0("x", 1:6), groups = rep(c("A", "B"), each = 3),
    background = "#202020"
  )
  expect_false(anyNA(colours))
  expect_no_error(grDevices::col2rgb(colours))
})


# ---- data interface ----------------------------------------------------------

test_that("data mode gives the same colours as the vector interface", {
  for (parent in list(species_colours, NULL)) {
    expect_message(
      from_data <- nest_palette(vet_patients_raw, "breed", "species", parent = parent),
      dropped_both
    )
    from_vectors <- nest_palette(
      parent = parent,
      categories = vet_keys,
      groups = as.character(vet_pairs$species)
    )
    expect_identical(as.vector(from_data), as.vector(from_vectors))
    expect_identical(attr(from_data, "report"), attr(from_vectors, "report"))
  }
})

test_that("data mode names colours 'group / category', in factor order", {
  expect_message(colours <- nest_palette(vet_patients_raw, "breed", "species"), dropped_both)

  expect_identical(names(colours), paste(vet_pairs$species, vet_pairs$breed, sep = " / "))
  expect_identical(unname(attr(colours, "groups")), as.character(vet_pairs$species))
  expect_identical(names(attr(colours, "groups")), names(colours))
})

test_that("in vet_patients_raw, Dog and Cat 'Mixed breed' get different colours", {
  for (parent in list(NULL, species_colours)) {
    expect_message(
      colours <- nest_palette(vet_patients_raw, "breed", "species", parent = parent),
      dropped_both
    )
    expect_true(all(c("Dog / Mixed breed", "Cat / Mixed breed") %in% names(colours)))
    expect_false(colours[["Dog / Mixed breed"]] == colours[["Cat / Mixed breed"]])
  }
})

test_that("the same category under different groups gets different colours", {
  d <- data.frame(
    species = c("Dog", "Dog", "Cat", "Cat"),
    breed = c("Mixed", "Lab", "Mixed", "Siamese")
  )
  for (parent in list(NULL, c(Dog = "#08519C", Cat = "#A50F15"))) {
    colours <- nest_palette(d, "breed", "species", parent = parent)

    expect_setequal(names(colours), c("Dog / Mixed", "Dog / Lab", "Cat / Mixed", "Cat / Siamese"))
    expect_false(colours[["Dog / Mixed"]] == colours[["Cat / Mixed"]])
    expect_identical(unname(attr(colours, "groups")[c("Dog / Mixed", "Cat / Mixed")]), c("Dog", "Cat"))
  }
})

test_that("data mode drops rows with missing values and reports the counts", {
  d <- data.frame(
    g = c("Dog", "Dog", "Cat", "Cat", NA, "Cat"),
    b = c("Mixed", "Lab", "Mixed", "Siamese", "Lab", NA)
  )
  expect_message(
    colours <- nest_palette(d, "b", "g"),
    "Dropped 2 of 6 rows with missing values \\(g: 1, b: 1\\)"
  )
  expect_length(colours, 4)
  expect_false(anyNA(names(colours)))
})

test_that("data mode ignores unused factor levels and keeps level order", {
  d <- data.frame(
    g = factor(c("Cat", "Dog", "Dog"), levels = c("Dog", "Fish", "Cat")),
    b = factor(c("Siamese", "Poodle", "Lab"), levels = c("Poodle", "Lab", "Siamese", "Unused"))
  )
  colours <- nest_palette(d, "b", "g")

  expect_identical(names(colours), c("Dog / Poodle", "Dog / Lab", "Cat / Siamese"))
  expect_setequal(attr(colours, "report")$group, c("Dog", "Cat"))
})

test_that("data-mode argument errors are clear", {
  expect_error(nest_palette(vet_patients_raw, "colour", "species"), "categories must be the name")
  expect_error(nest_palette(vet_patients_raw, "breed", "colour"), "groups must be the name")
  expect_error(nest_palette(vet_patients_raw, "breed", "breed"), "different columns")
  expect_error(nest_palette(list(a = 1), "a"), "data frame")
  expect_error(
    expect_message(
      nest_palette(vet_patients_raw, "breed", "species", parent = c(Dog = "red")),
      dropped_both
    ),
    "covering every group"
  )
})


# ---- groups = NULL: one hue per category -------------------------------------

test_that("without groups, each category gets its own evenly spaced hue", {
  colours <- nest_palette(categories = c("p", "q", "r"))

  expect_named(colours, c("p", "q", "r"))
  expect_null(attr(colours, "groups"))
  expect_identical(anyDuplicated(colours), 0L)
  expect_true(all(attr(colours, "report")$method == "generated distinct HCL hues"))

  # Evenly spaced hues 120 degrees apart, at one luminance.
  hcl <- methods::as(colorspace::hex2RGB(colours), "polarLUV")@coords
  expect_equal(unname(diff(hcl[, "H"])), c(120, 120), tolerance = 2)
  expect_equal(unname(hcl[, "L"]), rep(60, 3), tolerance = 1)
})

test_that("without groups, hues, chroma and luminance can still be set", {
  colours <- nest_palette(
    categories = c("p", "q"),
    hues = c(p = 250, q = 30), chroma = 30, luminance = c(50, 70)
  )
  hcl <- methods::as(colorspace::hex2RGB(colours), "polarLUV")@coords

  expect_equal(unname(hcl[, "H"]), c(250, 30), tolerance = 2)
  expect_equal(unname(hcl[, "C"]), c(30, 30), tolerance = 1)
  expect_equal(unname(hcl[, "L"]), c(60, 60), tolerance = 1)
  expect_error(
    nest_palette(categories = c("p", "q"), hues = c(p = 250)),
    "covering every group"
  )
})

test_that("data mode without groups colours each observed category", {
  expect_message(colours <- nest_palette(vet_patients_raw, "breed"), dropped_breed)

  # Without groups, "Mixed breed" is a single category (one colour).
  expect_identical(names(colours), levels(droplevels(vet_patients_raw$breed)))
  expect_null(attr(colours, "groups"))
  expect_identical(
    as.vector(colours),
    as.vector(nest_palette(categories = levels(droplevels(vet_patients_raw$breed))))
  )
})

test_that("parent without groups is rejected", {
  expect_error(
    nest_palette(categories = c("p", "q"), parent = c(A = "red")),
    "groups must also be supplied"
  )
  expect_error(
    expect_message(
      nest_palette(vet_patients_raw, "breed", parent = species_colours),
      dropped_breed
    ),
    "groups must also be supplied"
  )
})
