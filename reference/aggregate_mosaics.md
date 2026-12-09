# Lighter mosaics: coarser resolution and spectral indices

Makes, for each orthomosaic of `mosaics_dir` (typically the aligned
mosaics of
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)),
a lighter version at `resolution` (0.5 m by default), easy to handle in
QGIS or R, with the bands R, G, B and, optionally, RGB spectral indices
(see
[`rgb_indices()`](https://umr-amap.github.io/canobsR/reference/rgb_indices.md)
for the list and formulas).

- Each value is the **mean of the pixels** of the mosaic in the cell: an
  index is computed on each pixel (e.g. at 5 cm), then averaged, like
  the colour bands (mean of the index, not index of the mean colour).

- All the outputs are on **one grid**, aligned on multiples of the
  resolution and covering all the mosaics (option `common_extent`): the
  dates overlay exactly and can be stacked directly
  (`terra::rast(files)`).

- The background of the mosaics (pixels white or black in the 3 bands)
  is no data; cells covered by less than half of mosaic pixels are no
  data (NaN).

- Output: `out_dir/<mosaic name>_50cm.tif` (`_1m` for 1 m, etc.),
  float32, one band per variable, named (`R`, `G`, `B`, `GCC`, ...).
  Mosaics already done are skipped: the function can be run again after
  new dates.

- **Elevation models** (`dem = TRUE`): the elevation model of each
  mosaic (same file name; by default the folder `dem` written by
  [`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
  in its output, or by
  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
  next to its mosaics) is aggregated too, on **the same grid** as the
  mosaics (mean elevation of the valid pixels of each cell):
  `out_dir/dem/<mosaic name>_50cm.tif`, one band `elevation`.

- The versions and settings used are written in the metadata of each
  output (`terra::describe(file)`).

## Usage

``` r
aggregate_mosaics(
  mosaics_dir,
  out_dir,
  resolution = 0.5,
  indices = NULL,
  dem = FALSE,
  ...
)
```

## Arguments

- mosaics_dir:

  character. Folder of the mosaics.

- out_dir:

  character. Output folder.

- resolution:

  numeric. Pixel size of the outputs, in metres.

- indices:

  character. Indices to add after R, G and B, e.g. `c("GCC", "VARI")`
  (names and formulas: section Indices below), `"all"` for all of them;
  NULL (default) for R, G, B only.

- dem:

  `FALSE` (default), `TRUE` or the folder of the elevation models.
  `TRUE`: the folder `dem` inside `mosaics_dir` (output of
  [`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
  with `dem = TRUE`), otherwise next to it (output of
  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
  with `keep_dem = TRUE`).

- ...:

  Advanced options (an unknown name is an error): `common_extent`
  (TRUE), `min_coverage` (0.5: minimum fraction of a cell covered by
  mosaic pixels), `background` (c(255, 0): values of the background in
  the 3 bands), `overwrite` (FALSE), `epochs` (names of the mosaics to
  process), `suffix` (default "50cm" for 0.5 m).

## Value

Invisibly, a data.frame with one row per mosaic: `file`, `output`,
`status` ("done", "exists", "failed"), `hectares`, `seconds`, and `dem`
(with `dem`: "done", "exists", "no elevation model" or "failed"). A
warning lists the mosaics that failed.

## Indices

Available indices
([`rgb_indices()`](https://umr-amap.github.io/canobsR/reference/rgb_indices.md)
gives the same table). R, G, B: values of the bands; r, g, b: chromatic
coordinates (r = R / (R + G + B), etc.).

|         |                                         |                        |
|---------|-----------------------------------------|------------------------|
| Name    | Formula                                 | Reference              |
| `GCC`   | G / (R + G + B)                         | Richardson et al. 2007 |
| `RCC`   | R / (R + G + B)                         | Richardson et al. 2007 |
| `BCC`   | B / (R + G + B)                         | Richardson et al. 2007 |
| `ExG`   | 2g - r - b (chromatic coordinates)      | Woebbecke et al. 1995  |
| `ExR`   | 1.4r - g (chromatic coordinates)        | Meyer et al. 1998      |
| `ExGR`  | ExG - ExR                               | Meyer & Neto 2008      |
| `GLI`   | (2G - R - B) / (2G + R + B)             | Louhaichi et al. 2001  |
| `VARI`  | (G - R) / (G + R - B), bounded to -1..1 | Gitelson et al. 2002   |
| `NGRDI` | (G - R) / (G + R)                       | Tucker 1979            |
| `NDYI`  | (G - B) / (G + B)                       | Sulik & Long 2016      |
| `MGRVI` | (G^2 - R^2) / (G^2 + R^2)               | Bendig et al. 2015     |
| `RGBVI` | (G^2 - R B) / (G^2 + R B)               | Bendig et al. 2015     |
| `TGI`   | G - 0.39 R - 0.61 B                     | Hunt et al. 2013       |
| `CIVE`  | 0.441 R - 0.811 G + 0.385 B + 18.787    | Kataoka et al. 2003    |
| `VEG`   | G / (R^0.667 B^0.333)                   | Hague et al. 2006      |
| `BI`    | sqrt((R^2 + G^2 + B^2) / 3)             | brightness             |
| `SAT`   | (max - min) / max of R, G, B            | saturation (HSV)       |

## Examples

``` r
if (FALSE) { # \dontrun{
aggregate_mosaics("D:/bouamir/3_aligned", "D:/bouamir/4_mosaics_50cm", indices = c("GCC", "RCC", "BCC", "VARI"))
s <- terra::rast(list.files("D:/bouamir/4_mosaics_50cm", full.names = TRUE))   # all dates, all bands
# with the elevation models aligned by align_mosaics(dem = TRUE)
aggregate_mosaics("D:/bouamir/3_aligned", "D:/bouamir/4_mosaics_50cm", dem = TRUE)
} # }
```
