# catpalettes

## 1. Overview

`catpalettes` is an R package for assigning colours to categorical data, especially when categories belong to larger groups. It helps users find palettes with enough colours, compare their appearance, and create named category–colour mappings for charts. 

For nested categories, such as breeds within species, users can generate related shades from existing parent colours or create grouped colours independently. Original, grayscale, and colour vision deficiency previews help users inspect their choices before applying them to a plot, while this package also equipped with optional assessment and export functions support checking and reusing the colour mappings.

## 2. Installation and Setup

```r
#setting up for the environment
install.packages("devtools")
library(devtools)
devtools::install_github("Jie-jiao05/catpalettes")

#load with library
library(catpalettes)
```

## 3. Available Functions

| Function | What it does | Returns |
|---|---|---|
| `find_palettes()` | Lists discrete palettes with at least `n` colours. Optionally filters by type, such as `"qualitative"` for unordered categories. Candidates are sorted by name; no colour-separation screening is applied. | Candidate table containing palette IDs, available colour counts, types, and requested counts |
| `plot_palettes()` | Compares multiple candidate palettes in original, grayscale, or colour vision deficiency views. `max_palettes` limits the preview, not the search results. | ggplot comparison plot |
| `select_palette()` | Retrieves an existing palette or accepts custom colours, then assigns category names. Uses the first required number of colours; the user chooses the palette. | Showing selected color palette by using print(plot_palette(select_palette)) |
| `nest_palette()` | Creates related colours within groups. With `parent`, matches or generates shades based on existing group colours. Without `parent`, generates grouped colours using chosen or automatically assigned hues. Automatic assignment is deterministic, not random. | Named colour vector with group information and a report describing how colours were obtained |
| `plot_palette()` | Previews one category–colour mapping, with group labels when available. Supports original, grayscale, and colour vision deficiency views without requiring a pass/fail check. | ggplot category-colour preview |
| `assess_palette()` | Optionally measures the smallest pairwise colour difference in each view, identifies the closest category pair, and compares the difference with a threshold. Does not change or remove colours; the threshold is a reference, not an accessibility certification. | Assessment table |
| `export_palette()` | Saves category names, original colour codes, and available group information. Preserves transparency; use `saveRDS()` instead to retain the complete R object and report attributes. | CSV file |

`plot_palettes()` compares several palettes; `plot_palette()` displays one mapping. `nest_palette()` incorporates the previous `group_palette()` functionality.

## 4. Example

This example uses the included `vet_patients` dataset to select colours for species and create related shades for breeds within each species. Before using catpalettes, prepare unique category names and, for nested colours, one group label per category.
For a complete worked example, see the [Getting started vignette](vignettes/catpalettes.Rmd), or run `vignette("catpalettes", package = "catpalettes")` in R after installing with `devtools::install_github("Jie-jiao05/catpalettes", build_vignettes = TRUE)`.

Load the package with `library()` and the included dataset with `data()`.

```r
library(catpalettes)
data("vet_patients", package = "catpalettes")

# Prepare unique species and breed categories
species_names <- unique(as.character(vet_patients$species))
breed_data <- unique(vet_patients[, c("species", "breed")])

```

**Find palettes with `find_palettes()`** that have enough colours for the species. Use `type = NULL` to include all discrete palette types.

```r
candidates <- find_palettes(
  n    = length(species_names),
  type = "qualitative"  # <- Change to NULL to include all discrete types.
)

head(candidates)
```

**Compare candidates with `plot_palettes()`** in original and grayscale views. The preview does not filter out similar colours.

```r
plot_palettes(
  palettes     = candidates,
  views        = c("original", "grayscale"),
  max_palettes = 8  # <- Change how many palettes to display.
)
```

**Select a palette with `select_palette()`** and assign its colours to the species. Change the candidate row to choose a different palette.

```r
species_colours <- select_palette(
  palette    = candidates$palette_id[1],  # <- Change to your preferred row.
  categories = species_names
)
```

**Preview the selected mapping with `plot_palette()`** to see which colour belongs to each species.

```r
plot_palette(species_colours)
```

**Create nested colours with `nest_palette()`** for breeds using the selected species colours as `parent`. Use `plot_palette()` to preview the resulting mapping.

```r
breed_colours <- nest_palette(
  parent     = species_colours,
  categories = breed_data$breed,
  groups     = breed_data$species
)

plot_palette(breed_colours)
```
If there are non-unique categories between groups, (for example "mixed breed" in both cats and dogs), it is recommended to pipe in the entire dataframe and specify categories and groups using variable names instead of independent vectors. This allows the same category to be assigned different colours under different groups. 

```r
breed_colours <- nest_palette(
data = vet_patients_raw, 
categories = "breed", 
groups = "species", 
parent = species_colours
)

plot_palette(breed_colours)
```
Note that NAs in groups or categories will be dropped. 

Alternatively, **use `nest_palette()` without `parent`** to generate grouped colours automatically. This is an alternative to the previous call, not a required additional step.

```r
breed_colours <- nest_palette(
  categories = breed_data$breed,
  groups     = breed_data$species
)
```

**Assess colour separation with `assess_palette()`**, if needed. This reports results without changing the colours or preventing their use.

```r
assess_palette(
  colours   = breed_colours,
  threshold = 10  # <- Change the minimum colour difference to check.
)
```

**Export the mapping with `export_palette()`** to reuse the category colours outside this session.

```r
export_palette(
  colours = breed_colours,
  file    = "breed_colours.csv"  # <- Change the output filename.
)
```

## 5. Acknowledgements

catpalettes is built on [paletteer](https://github.com/EmilHvitfeldt/paletteer) by Emil Hvitfeldt, which brings together palettes from many R packages under one interface. `find_palettes()`, `select_palette()` and `plot_palettes()` look up palettes through paletteer when they run.

To make `nest_palette()` faster, catpalettes also stores the colours of 280 sequential palettes, taken through paletteer, from the following packages. Each palette keeps its original ID (e.g. `ggsci::emerald_tw3`), so its source is always shown. The palettes remain the work of their original authors; please cite the source package when you use one of its palettes.

amerika, awtools, beyonce, calecopal, cartography, colorBlindness, colRoz, dichromat, fishualize, futurevisions, ggprism, ggsci, ggthemes, grDevices, jcolors, khroma, lisa, MapPalettes, MexBrewer, miscpalettes, MoMAColors, nbapalettes, NineteenEightyR, nord, palettesForR, PNWColors, PrettyCols, rcartocolor, RColorBrewer, Redmonder, soilpalettes, tayloRswift, trekcolors, unikn, vapoRwave, werpals.

The stored palettes are rebuilt with [data-raw/sequential_palettes.R](data-raw/sequential_palettes.R).
