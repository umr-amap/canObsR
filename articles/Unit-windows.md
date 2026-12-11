# Unit windows of tree crowns

To label the phenophases of trees (leaf flush, flowering, leaf loss…),
one looks at each crown date after date. The whole mosaics are far too
heavy for that.
[`extract_unit_windows()`](https://umr-amap.github.io/canobsR/reference/extract_unit_windows.md)
cuts, in each mosaic of a series, a square image around each crown (a
**unit window**), with the outline of the crown in red and a title line:
date (and drone), species, id and width of the window in metres. Each
crown then has its own time series of small images.

## The minimum

Three things: the folder of the mosaics (typically the aligned mosaics
of
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)),
the file of the crown polygons, and the output folder. Two columns of
the crown file are used: the **identifier of each tree** (`tree_col`)
and its **species** (`species_col`).

``` r

library(canobsR)
uw <- extract_unit_windows(mosaics_dir = "D:/bouamir/3_aligned",
                           crowns      = "D:/bouamir/crowns.gpkg",
                           out_dir     = "D:/bouamir/unit_windows",
                           tree_col    = "id",           # column of the tree identifiers
                           species_col = "tx_sp_lvl")    # column of the species
```

    87 mosaics (20220326 to 20260120) x 5221 crowns = 454227 unit windows -> D:/bouamir/unit_windows
    Already made: 0 windows (listing of 174 folders: 0 s)
    Mosaics: 54014 x 41830 px, 5.0 cm, 3 bands, 4.2 GB, blocks 54014 x 1 (not tiled), LZW, no overview(s)
    To make: 454227 windows on 87 mosaics, in 2349 groups of up to 200 crowns; processes: 16
        2585/454227 windows (1 %), 5160 per min, remaining about 88 min
    [1/87] 20220326_Bouamir_ORTHO_aligned_local: 5221 windows; total 1 %, remaining about 85 min
    ...

The crown file is a GeoPackage, a shapefile or any format read by
[`sf::read_sf()`](https://r-spatial.github.io/sf/reference/st_read.html),
or an `sf` object already in R: one polygon (or multipolygon) per crown.
It may be in another coordinate system than the mosaics: the crowns are
reprojected. The mosaics are named `<site>_<YYYYMMDD>[_<drone>].tif`, as
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
and
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
name them; the date is also found in other names
(`20250115_Bouamir_ORTHO_aligned_local.tif`).

## Choosing the dates and the crowns

All the mosaics and all the crowns by default. To process part of them:

``` r

uw <- extract_unit_windows("D:/bouamir/3_aligned", "D:/bouamir/crowns.gpkg", "D:/bouamir/unit_windows",
                           tree_col = "id", species_col = "tx_sp_lvl",
                           from = "2025-01-01", to = "2025-12-31",          # dates (included)
                           species = c("Klainedoxa gabonensis", "Erythrophleum suaveolens"),
                           ids = NULL)                                      # or some tree identifiers
```

Any other selection is made in R, and the `sf` object is given as
`crowns`:

``` r

cr <- sf::read_sf("D:/bouamir/crowns.gpkg")
big <- cr[as.numeric(sf::st_area(cr)) > 200, ]                 # crowns larger than 200 m2
extract_unit_windows("D:/bouamir/3_aligned", big, "D:/bouamir/unit_windows",
                     tree_col = "id", species_col = "tx_sp_lvl")
```

When the folder of the mosaics holds other rasters (several versions of
each mosaic, for example), the option `pattern` keeps the files whose
names match it: `pattern = "_aligned_local\\.tif$"`. The option `epochs`
gives a list of epochs (`"20250115"`) or mosaic names instead of `from`
and `to`.

## Sub-folders and file names: `layout`

`layout` is the path of each image inside `out_dir`, written as a
template:

- `/` separates the sub-folders;
- the words between braces are replaced, for each crown and each mosaic,
  by its values;
- the extension (`.jpeg`) is added.

The default, `"{species}/ID_{id}_{species}_{epoch}"`, gives one folder
per species, and in it all the images of the trees of this species:

    unit_windows/
      Klainedoxa gabonensis/
        ID_2603_Klainedoxa gabonensis_20250115.jpeg
        ID_2603_Klainedoxa gabonensis_20250129.jpeg
        ID_2611_Klainedoxa gabonensis_20250115.jpeg
        ...
      Pycnanthus angolensis/
        ID_1_Pycnanthus angolensis_20250115.jpeg
        ...

### The words that can be used

| Word | Replaced by | Example |
|----|----|----|
| `{id}` | the identifier of the tree (column `tree_col`) | `2603` |
| `{species}` | the species (column `species_col`); missing: `indet` | `Klainedoxa gabonensis` |
| `{family}`, `{genus}`, `{plot}`… | any column of the crown file, by its name | `{tax_fam}` → `Irvingiaceae` |
| `{epoch}` | date and drone of the mosaic | `20250115`, `20250115_Matrice4E` |
| `{date}` | date of the mosaic (`YYYYMMDD`) | `20250115` |
| `{year}` | year of the mosaic | `2025` |
| `{drone}` | drone of the mosaic (empty for the main drone) | `Matrice4E` |
| [mosaic](https://github.com/ProjectMOSAIC/mosaic) | file name of the mosaic without `.tif` | `Bouamir_20250115` |

The values are made usable as file names: the characters not allowed
(`/ \ : * ? " < > |`) are replaced by `-`.

### Examples

For the crown 2603 of *Klainedoxa gabonensis* (family Irvingiaceae,
column `tax_fam`; genus *Klainedoxa*, column `tax_gen`), on the flight
of 15 January 2025:

| `layout` | Organisation | Image |
|----|----|----|
| `"{species}/ID_{id}_{species}_{epoch}"` (default) | one folder per species | `Klainedoxa gabonensis/ID_2603_Klainedoxa gabonensis_20250115.jpeg` |
| `"ID_{id}_{species}/ID_{id}_{species}_{epoch}"` | one folder per tree | `ID_2603_Klainedoxa gabonensis/ID_2603_Klainedoxa gabonensis_20250115.jpeg` |
| `"{epoch}/ID_{id}_{species}"` | one folder per date | `20250115/ID_2603_Klainedoxa gabonensis.jpeg` |
| `"{tax_fam}/{tax_gen}/{species}/ID_{id}_{epoch}"` | family, genus, species | `Irvingiaceae/Klainedoxa/Klainedoxa gabonensis/ID_2603_20250115.jpeg` |
| `"{species}/{year}/ID_{id}_{epoch}"` | species, then year | `Klainedoxa gabonensis/2025/ID_2603_20250115.jpeg` |
| `"{species}/ID_{id}/{epoch}"` | species, then tree | `Klainedoxa gabonensis/ID_2603/20250115.jpeg` |
| `"ID_{id}_{species}_{epoch}"` | all in `out_dir` | `ID_2603_Klainedoxa gabonensis_20250115.jpeg` |

For example, one folder per tree:

``` r

extract_unit_windows("D:/bouamir/3_aligned", "D:/bouamir/crowns.gpkg", "D:/bouamir/unit_windows_trees",
                     tree_col = "id", species_col = "tx_sp_lvl",
                     layout = "ID_{id}_{species}/ID_{id}_{species}_{epoch}")
```

    unit_windows_trees/
      ID_2603_Klainedoxa gabonensis/
        ID_2603_Klainedoxa gabonensis_20220326.jpeg
        ID_2603_Klainedoxa gabonensis_20220427.jpeg
        ...
      ID_2604_Pycnanthus angolensis/
        ...

### Two rules

- Each image must have its own name. The layout must contain `{epoch}`
  (or `{date}`, [mosaic](https://github.com/ProjectMOSAIC/mosaic)),
  otherwise the images of all the dates would have the same name, and
  `{id}`, otherwise the trees of a species would share their names. The
  function checks it before reading any mosaic, and stops with a message
  saying what to add. When two drones flew on the same day, `{date}` is
  not enough: use `{epoch}`, which contains the drone.
- Keeping the id, the species and the date in the **file name** (and not
  only in the folder names) is advised: an image moved to another
  folder, or sent alone, keeps its meaning.

## No data

A crown outside a mosaic (a flight that did not cover the whole site),
or on its background (white or black pixels), gets an image “NO DATA”,
so that each crown has an image at each date. With `no_data = "skip"`,
no image is written. `min_coverage = 0.5` also puts in “no data” the
crowns covered by the mosaic on less than half their area.

## Running again

The images already made are skipped: each output folder is listed once
at the start. After new flights, new crowns or an interruption, the same
call only makes the missing images:

    88 mosaics (20220326 to 20260203) x 5221 crowns = 459448 unit windows -> D:/bouamir/unit_windows
    Already made: 454227 windows (listing of 174 folders: 1 s)
    To make: 5221 windows on 1 mosaics, ...

`overwrite = TRUE` makes them all again (for example after changing
`size` or `buffer`).

## The result

[`extract_unit_windows()`](https://umr-amap.github.io/canobsR/reference/extract_unit_windows.md)
returns a table with one row per crown and mosaic:

``` r

head(uw)
#>   id               species    epoch       date                                   mosaic      file status coverage
#> 1  1 Pycnanthus angolensis 20220326 2022-03-26 20220326_Bouamir_ORTHO_aligned_local.tif D:/.../...   done    1.000
table(uw$status)          # done, exists, no data, failed
```

`coverage` is the part of the crown covered by mosaic pixels. The
coordinates of each image are kept in its comment (JPEG): the
georeferencing of the map, below the title line.

## Size of the windows

The window is the bounding box of the crown, made square, plus `buffer`
metres on each side (10 m by default). The image is `size` pixels wide
(800 by default) plus the title line. With `buffer = 10` and
`size = 800`, a crown of 20 m gives a window of 40 m, i.e. 5 cm per
pixel: the resolution of the mosaics.

## Time

Most of the time goes into reading the mosaics; the function says how
much at the end (`reading the mosaics: 91 % of the time`). Measured on a
laptop (28 threads) reading over the network mosaics of 4.4 GB at 5 cm:

| Crowns x dates | Time                     |
|----------------|--------------------------|
| 100 x 30       | 21 min                   |
| 5221 x 3       | 2.8 min (1 min per date) |

The cost is mostly per mosaic, not per crown: these mosaics are not
tiled (`blocks 54014 x 1 (not tiled)` in the first lines), so a window
reads whole rows of pixels, and a hundred crowns spread over the site
already read almost all the mosaic. Consequences:

- all the crowns of a site cost little more than a few: here about 1 min
  per date for 5221 crowns;
- for a few crowns, tiled mosaics (written with `TILED=YES`, as
  [`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
  writes them) would be read much faster;
- the speed of the network or of the disk sets the time: a copy of the
  mosaics on a local disk is faster;
- the progress is printed after each mosaic and every 30 seconds.

All the options:
[`?extract_unit_windows`](https://umr-amap.github.io/canobsR/reference/extract_unit_windows.md).
