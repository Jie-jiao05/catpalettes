# Creates R/sysdata.rda: the internal catalogue of sequential palettes that
# nest_palette() searches when parent colours are supplied. This reduces the runtime of nest_palette()
#
# Rebuild whenever paletteer is updated or .summarise_palette() changes.
# Run from the project root: source("data-raw/sequential_palettes.R")
#
# Note: use_data(internal = TRUE) rewrites the whole of R/sysdata.rda. If more
# internal objects are added later, pass them all in the same use_data() call.

devtools::load_all(".")

background <- .check_background("#FFFFFF")

dynamic <- as.data.frame(paletteer::palettes_dynamic_names)
dynamic <- dynamic[dynamic$type == "sequential", ]
discrete <- as.data.frame(paletteer::palettes_d_names)
discrete <- discrete[discrete$type == "sequential", ]

# Dynamic first, then discrete: nest_palette() keeps the first palette on ties,
# so this order is part of the matching behaviour.
listing <- rbind(
  data.frame(
    palette_id = paste(dynamic$package, dynamic$palette, sep = "::"),
    length = dynamic$length, source = "dynamic", stringsAsFactors = FALSE
  ),
  data.frame(
    palette_id = paste(discrete$package, discrete$palette, sep = "::"),
    length = discrete$length, source = "discrete", stringsAsFactors = FALSE
  )
)
message("Sequential palettes listed: ", nrow(listing),
        " (dynamic ", sum(listing$source == "dynamic"),
        ", discrete ", sum(listing$source == "discrete"), ")")

# No tryCatch: a palette that fails to load stops the build so it can be fixed,
# rather than silently disappearing from the catalogue.
sequential_palettes <- lapply(seq_len(nrow(listing)), function(i) {
  id <- listing$palette_id[i]
  raw <- if (listing$source[i] == "dynamic") {
    paletteer::paletteer_dynamic(id, listing$length[i])
  } else {
    paletteer::paletteer_d(id)
  }
  raw <- as.character(raw)
  list(
    palette_id = id,
    source = listing$source[i],
    raw = raw,
    opaque = all(grDevices::col2rgb(raw, alpha = TRUE)[4, ] == 255L),
    summary = .summarise_palette(id, listing$source[i], raw, background)
  )
})

n_usable <- sum(!vapply(sequential_palettes, function(x) is.null(x$summary), logical(1)))
n_transparent <- sum(!vapply(sequential_palettes, function(x) x$opaque, logical(1)))
message("Palettes with >= 2 usable shades: ", n_usable, " of ", length(sequential_palettes))
message("Palettes with transparent colours: ", n_transparent)

attr(sequential_palettes, "background") <- background
attr(sequential_palettes, "paletteer_version") <- as.character(utils::packageVersion("paletteer"))
attr(sequential_palettes, "built") <- as.character(Sys.Date())

usethis::use_data(sequential_palettes, internal = TRUE, overwrite = TRUE)
