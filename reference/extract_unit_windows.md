# Unit windows: a time series of images of each tree crown

Cuts, in each orthomosaic of `mosaics_dir` (typically the aligned
mosaics of
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)),
a square image (a "unit window") around each crown of a polygon file,
with the outline of the crown in red. The series of images of a crown
are used to label its phenophases (leaf flush, flowering, leaf loss...):
they are far easier to handle than the whole mosaics.

- **Window**: the bounding box of the crown, made square (its longest
  side) and enlarged by `buffer` metres on each side. The image is
  `size` pixels wide (the window is read at that size: average of the
  pixels of the mosaic), with a header line: date (and drone), species,
  id and width of the window in metres.

- **Selection**: all the mosaics and all the crowns by default; dates
  between `from` and `to`, crowns of `ids` or of `species` (or both).
  Any other selection: give an `sf` object already filtered as `crowns`.

- **Files**: `layout` sets the sub-folders and the names (section
  Layout). The id, the species and the date are in the file name by
  default, so that an image keeps its meaning when it is moved.

- **No data**: a crown outside a mosaic, or on its background (white or
  black pixels), gets an image "NO DATA" (or none, option
  `no_data = "skip"`), so that each crown has a complete series.

- **Run again**: the images already made are skipped (each output folder
  is listed once). After new flights, new crowns or an interruption, the
  same call only makes the missing images.

- **Speed**: only the window of each crown is read in the mosaics (never
  the whole mosaic); the crowns are processed in groups of neighbours
  (blocks of the mosaic read once for several crowns), the groups in
  parallel (`n_cores`). Progress is printed after each mosaic, and every
  30 seconds in between.

Mosaic names: `<site>_<YYYYMMDD>[_<drone>].tif` (names of
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
and
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md));
the date is also found in other names (`20250115_aligned_local.tif`). In
the names of the versions before 1.0, a date `99YYMMDD` is a flight of
the dock station on `20YYMMDD`: epoch `20YYMMDD_dockStation`. The option
`pattern` selects the files when the folder holds other rasters. The
crowns are reprojected to the system of the mosaics if needed.

## Usage

``` r
extract_unit_windows(
  mosaics_dir,
  crowns,
  out_dir,
  tree_col = "id",
  species_col = "species",
  layout = "{species}/ID_{id}_{species}_{epoch}",
  from = NULL,
  to = NULL,
  ids = NULL,
  species = NULL,
  buffer = 10,
  size = 800,
  n_cores = "auto",
  ...
)
```

## Arguments

- mosaics_dir:

  character. Folder of the mosaics (`.tif`, a date `YYYYMMDD` in their
  names).

- crowns:

  Path of the crown polygons (`.gpkg`, `.shp` or any format read by
  [`sf::read_sf()`](https://r-spatial.github.io/sf/reference/st_read.html)),
  or an `sf` object. One polygon (or multipolygon) per crown, with a
  column of tree identifiers (`tree_col`) and, for the default layout,
  of species (`species_col`).

- out_dir:

  character. Root folder of the images.

- tree_col:

  character. Column of the identifiers of the trees (one per crown):
  `{id}` in the layout, values of `ids`.

- species_col:

  character. Column of the species: `{species}` in the layout, values of
  `species`, title of the images. Missing values give `indet`.

- layout:

  character. Sub-folders and file names (section Layout and
  [`vignette("Unit-windows")`](https://umr-amap.github.io/canobsR/articles/Unit-windows.md)).

- from, to:

  Dates (`Date`, `"2025-01-15"` or `"20250115"`): only the mosaics
  between them (included). NULL: no limit.

- ids:

  Identifiers of the crowns to process (values of the column
  `tree_col`). NULL: all.

- species:

  Species to process (values of the column `species_col`). NULL: all.

- buffer:

  numeric. Margin around the crown, in metres.

- size:

  integer. Width of the images in pixels (without the header line).

- n_cores:

  Number of parallel processes, or `"auto"` (processors minus a few, at
  most 16).

- ...:

  Advanced options (an unknown name is an error):

  - `layer`: layer of a GeoPackage with several layers;

  - `pattern`: regular expression the file names of the mosaics must
    match, when the folder holds other rasters (e.g.
    `"_aligned_local\\.tif$"`);

  - `epochs`: epochs (e.g. `"20250115"`) or names of the mosaics
    (without `.tif`) to process, instead of `from` / `to`;

  - `overwrite` (FALSE): make again the images that exist;

  - `no_data` (`"image"`: an image "NO DATA"; `"skip"`: no image),
    `min_coverage` (0: minimum fraction of the crown covered by mosaic
    pixels; below it, no data), `background` (`c(255, 0)`: values of the
    background of the mosaics in the 3 bands);

  - `header` (TRUE), `outline` (`"red"`, any R colour), `outline_width`
    (2 pixels), `format` (`"jpeg"`, `"jpg"` or `"png"`), `quality` (90,
    JPEG);

  - `chunk` (200): crowns per group processed by a process.

## Value

Invisibly, a data.frame with one row per crown and mosaic: `id`,
`species`, `epoch`, `date`, `mosaic`, `file`, `status` (`"done"`,
`"exists"`, `"no data"`, `"failed"`) and `coverage` (fraction of the
crown covered by mosaic pixels; NA for the images that existed). A
warning lists the images that failed.

The coordinates of each image are in its comment (JPEG) or description
(PNG): geotransform of the map, below the header line.

## Layout

A path relative to `out_dir`, without extension: `/` separates the
sub-folders, and `{...}` are replaced for each crown and mosaic. The
extension (`.jpeg`) is added.

- Crown: `{id}`, `{species}` (the columns `tree_col` and `species_col`),
  or any column of the crown file (e.g. `{family}`, `{genus}`). Missing
  values give `indet`; characters not allowed in file names
  (`/ \ : * ? " < > |`) are replaced by `-`.

- Mosaic: `{epoch}` (date and drone: `20250115` or
  `20250115_Matrice4E`), `{date}` (`YYYYMMDD`), `{year}`, `{drone}`
  (empty for the main drone), `{mosaic}` (file name without `.tif`). The
  layout must contain `{epoch}`, `{date}` or `{mosaic}`, and tell the
  crowns apart (`{id}`).

|  |  |
|----|----|
| `layout` | Files (crown 2603 of *Klainedoxa gabonensis*, flight of 15 Jan 2025) |
| `"{species}/ID_{id}_{species}_{epoch}"` (default) | `Klainedoxa gabonensis/ID_2603_Klainedoxa gabonensis_20250115.jpeg` |
| `"ID_{id}_{species}/ID_{id}_{species}_{epoch}"` | one folder per crown: `ID_2603_Klainedoxa gabonensis/ID_2603_Klainedoxa gabonensis_20250115.jpeg` |
| `"{epoch}/ID_{id}_{species}"` | one folder per date: `20250115/ID_2603_Klainedoxa gabonensis.jpeg` |
| `"{family}/{genus}/{species}/ID_{id}_{epoch}"` | taxonomy: `Irvingiaceae/Klainedoxa/Klainedoxa gabonensis/ID_2603_20250115.jpeg` |
| `"{species}/{year}/ID_{id}_{epoch}"` | species, then year: `Klainedoxa gabonensis/2025/ID_2603_20250115.jpeg` |
| `"ID_{id}_{species}_{epoch}"` | all in `out_dir` |

## See also

[`vignette("Unit-windows")`](https://umr-amap.github.io/canobsR/articles/Unit-windows.md);
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
for the mosaics,
[`aggregate_mosaics()`](https://umr-amap.github.io/canobsR/reference/aggregate_mosaics.md)
for lighter whole mosaics.

## Examples

``` r
if (FALSE) { # \dontrun{
# all the crowns on all the aligned mosaics: one folder per species
extract_unit_windows("D:/bouamir/3_aligned", "D:/bouamir/crowns.gpkg", "D:/bouamir/unit_windows",
                     tree_col = "id", species_col = "tx_sp_lvl")

# one folder per tree, flights of 2025, two species
uw <- extract_unit_windows("D:/bouamir/3_aligned", "D:/bouamir/crowns.gpkg", "D:/bouamir/unit_windows",
                           tree_col = "id", species_col = "tx_sp_lvl",
                           layout = "ID_{id}_{species}/ID_{id}_{species}_{epoch}",
                           from = "2025-01-01", to = "2025-12-31",
                           species = c("Klainedoxa gabonensis", "Erythrophleum suaveolens"))
table(uw$status)

# a few crowns, any selection made in R; one folder per species and year
cr <- sf::read_sf("D:/bouamir/crowns.gpkg")
extract_unit_windows("D:/bouamir/3_aligned", cr[cr$tax_gen %in% "Dialium", ], "D:/bouamir/unit_windows_dialium",
                     tree_col = "id", species_col = "tx_sp_lvl", layout = "{species}/{year}/ID_{id}_{epoch}")
} # }
```
