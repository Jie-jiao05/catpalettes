# catpalettes 0.1.0

First release.

## Functions

* `find_palettes()` lists discrete palettes from 'paletteer' with enough
  colours for a set of categories, optionally filtered by palette type.
* `plot_palettes()` compares candidate palettes in original, grayscale and
  colour vision deficiency views.
* `select_palette()` assigns the colours of a chosen palette, or custom
  colours, to category names.
* `nest_palette()` creates related shades for categories within groups,
  either matched to existing parent colours or generated in HCL space.
* `plot_palette()` previews one category-colour mapping.
* `assess_palette()` reports the smallest colour difference between
  categories in each view.
* `export_palette()` saves a category-colour mapping to CSV.

## Working with data frames

* `find_palettes()`, `select_palette()` and `nest_palette()` accept a data
  frame through `data`, with `categories` (and `groups`) given as column
  names. Rows with missing values are dropped with a message, and unused
  factor levels are ignored.
* With `data` and `groups`, `nest_palette()` names colours
  `"group / category"`, so a category name shared by two groups gets a
  separate colour in each.
* `data` is the first argument of `select_palette()`, so `palette` must be
  named (e.g. `select_palette(palette = "RColorBrewer::Set2", n = 3)`).

## Data

* `vet_patients`: 925 simulated veterinary patients with species and breed,
  with no missing values.
* `vet_patients_raw`: the same 1,000 simulated patients before cleaning,
  including missing values and a breed name shared by dogs and cats.
