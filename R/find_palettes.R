#' Find palettes by size
#'
#' Find discrete palettes in paletteer that contain at least
#' the requested number of colours.
#'
#' @param data Optional data frame. If supplied, the number of
#'   colours needed is the number of distinct values in the
#'   `categories` column.
#' @param categories With `data`, the name of the column to colour
#'   (e.g. "species").
#' @param n Number of colours needed. Supply either `n`, or `data`
#'   and `categories`.
#' @param type Optional palette type (e.g. "qualitative").
#'   Defaults to NULL, which includes all palette types in the paletteer discrete palettes. 
#'   Specifying type of palettes will pull only discrete palettes of a certain type, with palette types: "qualitative", "sequential", and "divergent".
#'
#' @return A data frame with the following columns:
#'   - palette_id: Palette identifier.
#'   - n_available: Number of available colours.
#'   - type: Palette type.
#'   - n_selected: Number of requested colours.
#'
#' @details
#' Results are sorted alphabetically by palette identifier.
#' Palettes are not screened for colour accessibility.
#'
#' With `data`, only observed values are counted (unused factor
#' levels are ignored), and rows with a missing value in
#' `categories` are dropped with a message.
#'
#' @seealso [select_palette()], [assess_palette()], [plot_palettes()]
#' @export
#'
#' @examples
#' find_palettes(n = 5)
#'
#' find_palettes(n = 5, type = "qualitative")
#'
#' data(vet_patients)
#' find_palettes(data = vet_patients, categories = "species")
find_palettes <- function(data = NULL, categories = NULL, n = NULL, type = NULL) {
  if (!is.null(data)) {
    if (!is.null(n)) {
      stop("Supply either n, or data and categories, not both.", call. = FALSE)
    }
    n <- length(.categories_from_data(data, categories)$categories)
  } else if (!is.null(categories)) {
    stop("categories names a column, so data must also be supplied.", call. = FALSE)
  } else if (is.null(n)) {
    stop("Supply n, or data and categories.", call. = FALSE)
  }
  n <- .check_n(n)
  catalogue <- as.data.frame(paletteer::palettes_d_names)
  if (!is.null(type) && (!is.character(type) || length(type) != 1L ||
      is.na(type) || !type %in% catalogue$type)) {
    stop("Use a catalogue type (e.g. 'qualitative') or NULL.", call. = FALSE)
  }
  keep <- catalogue$length >= n
  if (!is.null(type)) keep <- keep & catalogue$type == type
  catalogue <- catalogue[keep, , drop = FALSE]
  result <- data.frame(
    palette_id = paste(catalogue$package, catalogue$palette, sep = "::"),
    n_available = catalogue$length,
    type = as.character(catalogue$type),
    n_selected = rep(n, nrow(catalogue)),
    stringsAsFactors = FALSE
  )
  result <- result[order(result$palette_id), , drop = FALSE]
  rownames(result) <- NULL
  if (!nrow(result)) message("No discrete palettes contain enough colours.")
  result
}