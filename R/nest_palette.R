#' Create a nested colour palette
#'
#' Assign similar shades to categories within the same group.
#'
#' @param data Optional data frame. If supplied, `categories` and
#'   `groups` are column names in `data`.
#' @param categories A vector of unique category names, or with
#'   `data`, the name of the category column (e.g. "breed").
#' @param groups A vector of group names, one per category, or with
#'   `data`, the name of the group column (e.g. "species"). If NULL,
#'   every category is its own group and receives its own hue.
#' @param parent Optional vector of parent colours, named by group.
#'   Requires `groups`.
#' @param hues Optional numeric vector of hues in degrees (range 0-360, e.g. 0 = red, 120 = green, 240 = blue), named by
#'   group (or by category when `groups` is NULL). 
#' @param chroma Chroma of generated colours. This is related to the colour intensity. Typical range between 0-100. Defaults to 60 when parent is null.
#' @param luminance Two numeric values specifying the luminance (perceived brightness)
#'   range (0-100). Defaults to c(35, 85).
#' @param max_delta_e Maximum colour distance between a parent
#'   colour and a matching palette shade.
#' @param max_hue_spread Maximum hue spread within a matching
#'   palette, ranging from 0 to 180 degrees.
#' @param sources Palette sources to search: "dynamic",
#'   "discrete", or both.
#' @param background A single opaque background colour.
#'
#' @return A named character vector of colours with two attributes:
#'   - groups: Group membership for each category (absent when
#'     `groups` is NULL).
#'   - report: A data frame describing how colours were selected
#'     for each group.
#'
#' @details
#' If groups is NULL, each category is treated as its own group:
#' categories receive evenly spaced hues (or the supplied `hues`)
#' at the middle of the luminance range.
#'
#' If parent is NULL, colours are generated in the HCL colour
#' space using supplied or automatically selected hues.
#'
#' If parent colours are supplied, the function searches for
#' matching sequential palettes. If no match is found, shades
#' are generated from the parent colour.
#'
#' The hues and chroma arguments can only be specified when
#' parent is NULL. The max_delta_e, max_hue_spread and sources
#' arguments can only be specified when parent colours are supplied.
#'
#' With `data` and `groups`, colours are assigned to each observed
#' group-category pair and named "group / category" (e.g.
#' "Dog / Mixed breed"), so the same category name under different
#' groups gets different colours. Map it in ggplot2 with
#' `fill = paste(species, breed, sep = " / ")`. Unused factor levels
#' are ignored, and rows with a missing value in either column are
#' dropped with a message.
#'
#' @seealso [select_palette()], [plot_palette()], [export_palette()]
#' @export
#'
#' @examples
#' # Without parent colours
#' nest_palette(
#'   categories = c("A1", "A2", "B1", "B2"),
#'   groups = c("A", "A", "B", "B")
#' )
#'
#' # From a data frame
#' data(vet_patients)
#' nest_palette(vet_patients, categories = "breed", groups = "species")
#'
#' # With parent colours
#' \dontrun{
#' nest_palette(
#'   parent = c(A = "blue", B = "red"),
#'   categories = c("A1", "A2", "B1", "B2"),
#'   groups = c("A", "A", "B", "B")
#' )
#' }
nest_palette <- function(
    data = NULL, categories, groups = NULL, parent = NULL, hues = NULL,
    chroma = NULL, luminance = c(35, 85), max_delta_e = NULL,
    max_hue_spread = NULL, sources = NULL, background = "#FFFFFF") {
  if (!is.null(data)) {
    extracted <- .categories_from_data(data, categories, groups)
    groups <- extracted$groups
    categories <- if (is.null(groups)) {
      extracted$categories
    } else {
      paste(groups, extracted$categories, sep = .key_sep)
    }
  }
  categories <- .check_categories(categories)
  flat <- is.null(groups)
  if (flat) {
    if (!is.null(parent)) {
      stop("parent colours are named by group, so groups must also be supplied.",
           call. = FALSE)
    }
    groups <- categories                 # each category is its own group
  }
  groups <- .check_groups(groups, length(categories))
  background <- .check_background(background)

  if (is.null(parent)) {
    if (!is.null(max_delta_e) || !is.null(max_hue_spread) || !is.null(sources)) {
      stop("Matching settings require parent colours.", call. = FALSE)
    }
    if (is.null(chroma)) chroma <- 60
    result <- .generate_groups(categories, groups, hues, luminance, chroma)
    if (flat) attr(result, "groups") <- NULL
    group_names <- unique(groups)
    # Report parent matching as not applicable for independently generated colours.
    attr(result, "report") <- data.frame(
      group = group_names, parent = NA_character_,
      n = vapply(group_names, function(g) sum(groups == g), integer(1)),
      hue = NA_real_, chroma = chroma, luminance = NA_real_,
      method = if (flat) "generated distinct HCL hues" else "generated grouped HCL colours",
      palette_id = NA_character_, delta_e = NA_real_,
      row.names = NULL, stringsAsFactors = FALSE
    )
    return(result)
  }

  if (!is.null(hues) || !is.null(chroma)) {
    stop("Use hues and chroma only when parent is omitted.", call. = FALSE)
  }
  if (is.null(max_delta_e)){ 
    max_delta_e    <- 10
  }
  if (is.null(max_hue_spread)) {
    max_hue_spread <- 20
  }
  if (is.null(sources)){
    sources        <- c("dynamic", "discrete")
  }
  if (is.null(names(parent)) || anyNA(names(parent)) ||
      any(!nzchar(trimws(names(parent)))) || anyDuplicated(names(parent))) {
    stop("parent must have unique, non-empty group names.", call. = FALSE)
  }
  max_hue_spread <- .check_threshold(max_hue_spread)
  if (max_hue_spread > 180) {
    stop("max_hue_spread must be between 0 and 180 degrees.", call. = FALSE)
  }
  .nest_from_parent(
    parent = parent, categories = categories, groups = groups,
    max_delta_e = max_delta_e, max_hue_spread = max_hue_spread,
    luminance = luminance, sources = sources, background = background
  )
}
