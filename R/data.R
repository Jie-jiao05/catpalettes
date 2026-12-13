#' Simulated veterinary patient data
#'
#' A cleaned version of [vet_patients_raw]: 925 simulated animals
#' treated at a veterinary clinic, with no missing values and no
#' cats recorded as "Mixed breed". The dataset contains species
#' and breed information for demonstrating categorical and nested
#' colour palettes.
#'
#' @format A data frame with 925 rows and 3 variables:
#' \describe{
#'   \item{id}{Unique animal identifier, matching `id` in
#'     [vet_patients_raw].}
#'   \item{species}{Factor indicating the animal species:
#'     Dog, Cat, Rabbit, Bird, or Reptile.}
#'   \item{breed}{Factor indicating the animal breed, with
#'     22 possible breed categories across the five species.}
#' }
#'
#' @details
#' Created from [vet_patients_raw] by removing the 50 animals with a
#' missing species or breed, then the 25 cats recorded as
#' "Mixed breed". Each breed name therefore belongs to one species
#' only. Factor levels are the same as in [vet_patients_raw].
#'
#' @source Simulated data generated for the catpalettes package
#'   using a random seed of 2026, in `data-raw/vet_patients.R`.
#'   All observations are fictional.
#'
#' @seealso [vet_patients_raw] for the version with missing values
#'   and shared breed names.
#'
#' @examples
#' data(vet_patients)
#' head(vet_patients)
#' table(vet_patients$species)
#' table(vet_patients$species, vet_patients$breed)
"vet_patients"

#' Simulated veterinary patient data, including messy records
#'
#' A simulated dataset of 1,000 animals treated at a veterinary
#' clinic, including missing values and a breed name shared between
#' species. See [vet_patients] for the cleaned version.
#'
#' @format A data frame with 1,000 rows and 3 variables:
#' \describe{
#'   \item{id}{Unique animal identifier.}
#'   \item{species}{Factor indicating the animal species:
#'     Dog, Cat, Rabbit, Bird, or Reptile. Missing for 20 animals.}
#'   \item{breed}{Factor indicating the animal breed, with
#'     22 possible breed categories across the five species.
#'     Missing for 30 animals.}
#' }
#'
#' @details
#' "Mixed breed" occurs under both Dog and Cat, so the same breed
#' name belongs to two species. Together with the missing values,
#' this demonstrates how [nest_palette()] and [find_palettes()]
#' handle shared category names and incomplete data.
#'
#' @source Simulated data generated for the catpalettes package
#'   using a random seed of 2026, in `data-raw/vet_patients.R`.
#'   All observations are fictional.
#'
#' @examples
#' data(vet_patients_raw)
#' head(vet_patients_raw)
#' table(vet_patients_raw$species, useNA = "ifany")
#' table(vet_patients_raw$species, vet_patients_raw$breed, useNA = "ifany")
"vet_patients_raw"

