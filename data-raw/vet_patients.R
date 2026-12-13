# Creates data/vet_patients_raw.rda and data/vet_patients.rda: a hypothetical
# dataset of 1,000 animals treated at a vet clinic. All values are simulated
# (fictional).
#  - vet_patients_raw: the full simulated data, including missing values and
#    cats recorded as "Mixed breed".
#  - vet_patients: vet_patients_raw without rows that have a missing species or
#    breed, and without cats recorded as "Mixed breed".
# Run from the project root: source("data-raw/vet_patients.R")

set.seed(2026)

# Breeds within each species, with relative frequencies.
breeds <- list(
  Dog = c(
    "Labrador Retriever" = 0.22, "German Shepherd" = 0.15,
    "Golden Retriever" = 0.14, "French Bulldog" = 0.12,
    "Beagle" = 0.10, "Poodle" = 0.09, "Dachshund" = 0.08,
    "Mixed breed" = 0.10
  ),
  Cat = c(
    "Domestic Shorthair" = 0.40, "Domestic Longhair" = 0.15,
    "Siamese" = 0.12, "Maine Coon" = 0.12, "Persian" = 0.11,
    "Ragdoll" = 0.10
  ),
  Rabbit = c(
    "Holland Lop" = 0.40, "Netherland Dwarf" = 0.35, "Lionhead" = 0.25
  ),
  Bird = c(
    "Budgerigar" = 0.45, "Cockatiel" = 0.35, "African Grey" = 0.20
  ),
  Reptile = c(
    "Bearded Dragon" = 0.55, "Leopard Gecko" = 0.45
  )
)

species_prob <- c(Dog = 0.50, Cat = 0.33, Rabbit = 0.08, Bird = 0.05, Reptile = 0.04)

n <- 1000L
species <- sample(names(species_prob), n, replace = TRUE, prob = species_prob)
breed <- vapply(
  species,
  function(s) sample(names(breeds[[s]]), 1L, prob = breeds[[s]]),
  character(1),
  USE.NAMES = FALSE
)

vet_patients <- data.frame(
  id = seq_len(n),
  species = factor(species, levels = names(species_prob)),
  breed = factor(breed, levels = unlist(lapply(breeds, names), use.names = FALSE))
)

# ---- Added messiness, for demonstrating catpalettes features ----------------
# Done after the main simulation (same RNG stream), so every value above is
# unchanged except in the rows selected here. The three row sets are disjoint.
#  - Some cats are "Mixed breed", a breed name shared with Dog, so the same
#    category appears under two groups.
#  - Some rows have a missing species or a missing breed.
cat_rows <- which(vet_patients$species == "Cat")
mixed_cat_rows <- sample(cat_rows, 25L)
vet_patients$breed[mixed_cat_rows] <- "Mixed breed"

na_rows <- sample(setdiff(seq_len(n), mixed_cat_rows), 50L)
na_species_rows <- na_rows[1:20]
na_breed_rows <- na_rows[21:50]
vet_patients$species[na_species_rows] <- NA
vet_patients$breed[na_breed_rows] <- NA

# na.rm = TRUE: rows with a missing species or breed are not Cat / Mixed breed.
message("Cat / Mixed breed rows: ", sum(vet_patients$species == "Cat" &
                                          vet_patients$breed == "Mixed breed", na.rm = TRUE))
message("Missing species: ", sum(is.na(vet_patients$species)),
        "; missing breed: ", sum(is.na(vet_patients$breed)))

vet_patients_raw <- vet_patients
save(vet_patients_raw, file = "data/vet_patients_raw.rda", compress = "xz")

# ---- Clean version -----------------------------------------------------------
# Drops rows with a missing species or breed, then cats recorded as "Mixed breed".
# Factor levels are kept as in vet_patients_raw ("Mixed breed" is still a Dog
# breed). id is kept, so rows can be traced back to vet_patients_raw.
message("vet_patients_raw rows: ", nrow(vet_patients_raw))

vet_patients <- vet_patients_raw[!is.na(vet_patients_raw$species) &
                                   !is.na(vet_patients_raw$breed), ]
message("After removing missing species/breed: ", nrow(vet_patients))

vet_patients <- vet_patients[!(vet_patients$species == "Cat" &
                                 vet_patients$breed == "Mixed breed"), ]
message("After removing Cat / Mixed breed: ", nrow(vet_patients))

rownames(vet_patients) <- NULL
save(vet_patients, file = "data/vet_patients.rda", compress = "xz")
