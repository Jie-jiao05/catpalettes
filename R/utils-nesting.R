#' Generate grouped colours
#'
#' Generate related colour shades for categories belonging
#' to the same group using the HCL colour space.
#'
#' @param categories A vector of unique category names.
#' @param groups A vector specifying group membership.
#' @param hues Optional numeric vector of group hues.
#' @param luminance Two numeric values specifying the
#'   luminance range.
#' @param chroma Numeric value specifying colour chroma.
#' @return A named character vector of grouped colours.
#' @noRd
.generate_groups <- function(
    categories, groups, hues = NULL, luminance = c(45, 80), chroma = 45) {
  categories <- .check_categories(categories)
  groups <- .check_groups(groups, length(categories))
  luminance <- .check_luminance(luminance)
  if (!is.numeric(chroma) || length(chroma) != 1L || is.na(chroma) ||
      !is.finite(chroma) || chroma < 0) {
    stop("chroma must be a finite non-negative number.")
  }

  group_names <- sort(unique(groups), method = "radix")
  if (is.null(hues)) {
    positions <- seq(0, 360, length.out = length(group_names) + 1L)
    hues <- stats::setNames(
      (15 + positions[seq_along(group_names)]) %% 360, group_names
    )
  } else {
    if (!is.numeric(hues) || is.null(names(hues)) || anyDuplicated(names(hues)) ||
        !all(group_names %in% names(hues)) || anyNA(hues) || any(!is.finite(hues))) {
      stop("hues must be a named numeric vector covering every group.")
    }
    hues <- hues[group_names] %% 360
  }

  result <- stats::setNames(rep(NA_character_, length(categories)), categories)
  for (group in group_names) {
    members <- sort(categories[groups == group], method = "radix")
    lightness <- if (length(members) == 1L) {
      mean(luminance)
    } else {
      seq(luminance[1], luminance[2], length.out = length(members))
    }
    result[members] <- grDevices::hcl(
      h = hues[[group]], c = chroma, l = lightness, fixup = TRUE
    )
  }
  attr(result, "groups") <- stats::setNames(groups, categories)
  result
}


#' Convert colours to HCL coordinates
#'
#' @param colours A character vector of valid colours.
#' @return A matrix of hue, chroma and luminance coordinates.
#' @noRd
.hcl_coords <- function(colours) {
  colourspace <- methods::as(colorspace::hex2RGB(colours), "polarLUV")
  coords <- colorspace::coords(colourspace)
  coords[is.na(coords[, "H"]), "H"] <- 0
  coords
}


#' Convert colours to CIELAB coordinates
#'
#' @param colours A character vector of valid colours.
#' @return A matrix of CIELAB colour coordinates.
#' @noRd
.lab_coords <- function(colours) {
  rgb <- t(grDevices::col2rgb(colours)) / 255
  grDevices::convertColor(rgb, from = "sRGB", to = "Lab", scale.in = 1)
}


#' Calculate circular hue differences
#'
#' @param a Numeric hue values in degrees.
#' @param b Numeric hue values in degrees.
#' @return Numeric values representing the shortest circular
#'   differences between hues in degrees.
#' @noRd
.hue_difference <- function(a, b) {
  d <- abs(a - b) %% 360
  pmin(d, 360 - d)
}


#' Summarise one palette for parent matching
#'
#' Flattens a palette onto the background, keeps its coloured
#' shades, orders them dark to light and measures hue spread.
#' Shared by data-raw/sequential_palettes.R (build time) and
#' .sequential_catalogue() (run time, transparent palettes only).
#'
#' @param palette_id A paletteer identifier.
#' @param source "dynamic" or "discrete".
#' @param colours A character vector of the palette's colours.
#' @param background A single opaque background colour.
#' @return A list with palette_id, source, colours, lab and
#'   hue_spread, or NULL if fewer than two shades are usable.
#' @noRd
.summarise_palette <- function(palette_id, source, colours, background) {
  colours <- unname(.flatten_colours(colours, background))
  hcl <- .hcl_coords(colours)
  # Keep coloured shades only: drop near-white, near-black and grey ends.
  usable <- hcl[, "L"] >= 15 & hcl[, "L"] <= 92 & hcl[, "C"] >= 15
  if (sum(usable) < 2L) return(NULL)
  colours <- colours[usable]
  hcl <- hcl[usable, , drop = FALSE]
  radians <- hcl[, "H"] * pi / 180
  weights <- hcl[, "C"]
  mean_hue <- (atan2(sum(weights * sin(radians)),
                     sum(weights * cos(radians))) * 180 / pi) %% 360
  ordered <- order(hcl[, "L"])                     # dark to light
  list(
    palette_id = palette_id, source = source,
    colours = colours[ordered],
    lab = .lab_coords(colours[ordered]),
    hue_spread = max(.hue_difference(hcl[, "H"], mean_hue))
  )
}


#' Get the catalogue of sequential colour palettes
#'
#' Reads the precomputed catalogue in R/sysdata.rda
#' (`sequential_palettes`, built by data-raw/sequential_palettes.R
#' on a white background). Palettes with transparent colours are
#' re-summarised when a different background is requested.
#'
#' @param sources A character vector specifying the palette
#'   sources: "dynamic", "discrete", or both.
#' @param background A single opaque background colour.
#' @return A list containing sequential palette information.
#' @noRd
.sequential_catalogue <- function(sources, background) {
  entries <- Filter(function(x) x$source %in% sources, sequential_palettes)
  same_background <- identical(background, attr(sequential_palettes, "background"))
  catalogue <- lapply(entries, function(x) {
    if (x$opaque || same_background) return(x$summary)
    .summarise_palette(x$palette_id, x$source, x$raw, background)
  })
  Filter(Negate(is.null), catalogue)
}


#' Generate nested colours from parent colours
#'
#' Generate related colour shades for each group by matching
#' parent colours to sequential palettes or generating
#' shades using the HCL colour space.
#'
#' @param parent A named character vector of parent colours.
#' @param categories A vector of unique category names.
#' @param groups A vector specifying group membership.
#' @param max_delta_e Maximum acceptable colour distance
#'   between a parent colour and a candidate shade.
#' @param max_hue_spread Maximum acceptable hue spread
#'   within a candidate palette.
#' @param luminance Two numeric values specifying the
#'   luminance range.
#' @param sources A character vector specifying the palette
#'   sources to search.
#' @param background A single opaque background colour.
#' @return A named character vector of nested colours
#'   with group and report attributes.
#' @noRd
.nest_from_parent <- function(
    parent, categories, groups, max_delta_e = 10, max_hue_spread = 20,
    luminance = c(35, 85), sources = c("dynamic", "discrete"),
    background = "#FFFFFF") {
  parent <- .check_colours(parent)
  categories <- .check_categories(categories)
  groups <- .check_groups(groups, length(categories))
  background <- .check_background(background)
  if (is.null(names(parent)) || !all(unique(groups) %in% names(parent))) {
    stop("parent must be a named colour vector covering every group, ",
         "e.g. the output of select_palette().", call. = FALSE)
  }
  max_delta_e <- .check_threshold(max_delta_e)
  luminance <- .check_luminance(luminance)
  sources <- match.arg(sources, c("dynamic", "discrete"), several.ok = TRUE)

  catalogue <- .sequential_catalogue(sources, background)
  flat_parent <- .flatten_colours(parent, background)
  result <- stats::setNames(rep(NA_character_, length(categories)), categories)
  report <- list()

  for (group in unique(groups)) {
    members <- categories[groups == group]       # keeps input order
    k <- length(members)
    hcl <- .hcl_coords(flat_parent[[group]])
    row <- data.frame(
      group = group, parent = parent[[group]], n = k,
      hue = round(hcl[, "H"]), chroma = round(hcl[, "C"]),
      luminance = round(hcl[, "L"]), method = NA_character_,
      palette_id = NA_character_, delta_e = NA_real_, stringsAsFactors = FALSE
    )

    if (k == 1L) {
      result[members] <- parent[[group]]
      row$method <- "parent colour"
      report[[group]] <- row
      next
    }

    # Closest single-hue sequential palette with enough shades.
    parent_lab <- .lab_coords(flat_parent[[group]])
    best <- NULL
    best_delta <- Inf
    for (candidate in catalogue) {
      if (candidate$hue_spread > max_hue_spread ||
          length(candidate$colours) < k) next
      delta <- min(sqrt(colSums((t(candidate$lab) - parent_lab[1, ])^2)))
      if (delta < best_delta) {
        best <- candidate
        best_delta <- delta
      }
    }

    if (!is.null(best) && best_delta <= max_delta_e) {
      # k evenly spaced shades, darkest to the first category.
      result[members] <- best$colours[
        round(seq(1, length(best$colours), length.out = k))
      ]
      row$method <- paste(best$source, "palette")
      row$palette_id <- best$palette_id
      row$delta_e <- round(best_delta, 1)
    } else {
      result[members] <- grDevices::hcl(
        h = hcl[, "H"], c = hcl[, "C"],
        l = seq(luminance[1], luminance[2], length.out = k), fixup = TRUE
      )
      row$method <- "generated (parent hue + chroma)"
      if (!is.null(best)) row$delta_e <- round(best_delta, 1)
    }
    report[[group]] <- row
  }

  report <- do.call(rbind, report)
  rownames(report) <- NULL
  attr(result, "groups") <- stats::setNames(groups, categories)
  attr(result, "report") <- report
  result
}
