# canobsR

[![Licence
MIT](https://img.shields.io/badge/licence-MIT-blue.svg)](https://umr-amap.github.io/canobsR/LICENSE)

**Time series of drone orthomosaics of forest canopies: from the raw
flights to analysis-ready mosaics.**

canobsR is the processing chain of the [canobs](https://www.canobs.net)
drone observatories: RGB drone flights repeated over the same forest
canopy every two weeks, for years, to follow the functioning and the
dynamics of the canopy (leaf phenology of each tree crown, tree falls,
gaps…). From the folders of raw images of the flights, canobsR makes
orthomosaics of all the dates that overlay to a few centimetres, then
lighter mosaics and spectral indices, ready for the analysis.

## Why canobsR

- **Mosaics that overlay, without ground control points.** The photos of
  several dates are aligned together in one photogrammetric block (the
  Time-SIFT method): the mosaics of these dates share the same geometry
  (about 2 cm between dates on our test data).
- **Long series.** The dates are processed in chunks (10 dates by
  default); the chunks are then co-registered with AROSICS, one
  transformation per chunk.
- **Free or commercial photogrammetry.** OpenDroneMap (free, default) or
  Agisoft Metashape (licence).
- **Made for real conditions.** Laptops and servers, images on network
  drives, runs of several days that resume where they stopped, settings
  suggested from the computer and the data, a summary after each step.
- **Easy to install.** A thin R package; its Python part (canobspy) runs
  in a separate process, in an environment installed by one function.

## Installation

The minimum, once per computer:

``` r

install.packages("remotes")
remotes::install_github("umr-amap/canobsR")
canobsR::canobs_setup()   # Python environment (GDAL, AROSICS), ODM on Windows, checks: 10-25 min
```

Everything is typed in R (RStudio), on Windows as on Linux.
[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
ends with what is left to do, if anything. On **Windows**, it offers to
install ODM, the photogrammetry engine (a few minutes). On **Linux**,
ODM is compiled afterwards with
[`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md)
(1-2 h); two steps need the administrator password, typed in a terminal
(RStudio has one, tab *Terminal*): the system libraries of the R
packages, once, before these commands, and the compilation of ODM, which
[`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md)
starts in that terminal by itself.
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
checks the installation at any time. Optionally,
[`canobs_install_metashape()`](https://umr-amap.github.io/canobsR/reference/canobs_install_metashape.md)
for Metashape. The version before 1.0 (package `canObsR`) stays
available: `remotes::install_github("umr-amap/canobsR@legacy-v0")` (see
`NEWS.md`). Details: [installation
guide](https://umr-amap.github.io/canobsR/articles/Installation-guide.html).

**Test data**: 3 flights over the same forest (133 images), on Zenodo
([download
canObsR_data.zip](https://zenodo.org/records/14748367/files/canObsR_data.zip?download=1&preview=1));
the flight folders are in `canObsR_data/1_my_drone_data`. Run the steps
below on it to check that everything works.

## A typical run

The flights of a site are in one folder, one subfolder per flight, named
with its date: `RGB_20250115`, `RGB_20250129`… (see below). The six
steps:

``` r

library(canobsR)
flights <- "D:/my_site/1_flights"        # one folder per flight
out     <- "D:/my_site/2_mosaics"
ref     <- "D:/my_site/lidar/dsm.tif"  # well georeferenced reference: lidar model, orthophoto with GCPs...

# 1. check the images
chk <- check_flights(flights)
# 2. settings for this computer and these data
s <- suggest_settings(flights, out_dir = out)
# 3. plan of the chunks of dates (plan.csv): look at it, edit it if needed
plan <- plan_mosaics(flights, out, settings = s)
# 4. orthomosaics, chunk by chunk (Time-SIFT)
generate_mosaics(plan, settings = s)
# 5. co-registration of all the dates on the reference
align_mosaics(file.path(out, "orthomosaics"), file.path(out, "aligned"), reference = ref)
# 6. 50 cm mosaics and spectral indices
aggregate_mosaics(file.path(out, "aligned"), file.path(out, "mosaics_50cm"),
                  indices = c("GCC", "VARI"))
```

1.  [`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md)
    reads the EXIF of the images: dates of the shots, GPS, cameras,
    duplicates, folder names. Nothing is changed.
2.  [`suggest_settings()`](https://umr-amap.github.io/canobsR/reference/suggest_settings.md)
    measures the computer (processors, memory, GPU, disk) and the data
    (dates, images per date), estimates time, memory and disk for
    several chunk sizes, and suggests the settings.
3.  [`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)
    shares the dates in chunks (10 dates by default, spread over the
    whole series) and writes the plan in `plan.csv`. The plan can be
    edited in R or in a spreadsheet, or made by hand, before processing.
4.  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
    makes one orthomosaic per date with Time-SIFT, chunk by chunk of the
    plan. It can stop and resume: the mosaics already made are kept.
5.  [`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
    co-registers all the mosaics on a **reference** (AROSICS, one
    transformation per chunk): the drone GPS places the mosaics to
    decimetres or metres only, so a well georeferenced raster is needed,
    e.g. a lidar model or an orthophoto with ground control points. By
    default all the dates are aligned on this reference
    (`mode = "fixed"`); other modes in
    [`vignette("Align-orthomosaics")`](https://umr-amap.github.io/canobsR/articles/Align-orthomosaics.md).
6.  [`aggregate_mosaics()`](https://umr-amap.github.io/canobsR/reference/aggregate_mosaics.md)
    makes lighter mosaics (0.5 m by default) with the spectral indices
    chosen
    ([`rgb_indices()`](https://umr-amap.github.io/canobsR/reference/rgb_indices.md)
    lists them).

## The folder of flights

| Folder name | Meaning |
|----|----|
| `RGB_20250115` | flight of 15 January 2025, main drone |
| `RGB_20250115_M4E` | same date, another drone (M4E): planned in its own chunks |
| `notes`, `_old`, `.git` | no date, or starting with `_` or `.`: ignored |

All the images of a folder (sub-folders included) make one mosaic. The
prefix (`RGB_`) is free; the date is `YYYYMMDD`.

## What you get

``` R
2_mosaics/
  plan.csv               chunks of dates
  journal.csv            what is done, failed, how long
  orthomosaics/          one GeoTIFF per date (5 cm by default)
  aligned/               the same, co-registered (align_mosaics)
  mosaics_50cm/          0.5 m mosaics with indices (aggregate_mosaics)
  logs/                  log, resources and summary of each chunk
```

## Documentation

- [Installation](https://umr-amap.github.io/canobsR/articles/Installation-guide.html)
- [Orthomosaics of a long
  series](https://umr-amap.github.io/canobsR/articles/Generate-orthomosaics.html)
- [Co-registration of a series of
  orthomosaics](https://umr-amap.github.io/canobsR/articles/Align-orthomosaics.html)
- [Lighter mosaics and spectral
  indices](https://umr-amap.github.io/canobsR/articles/Aggregate-mosaics.html)
- [Unit windows of tree
  crowns](https://umr-amap.github.io/canobsR/articles/Unit-windows.html)
- [canobspy: the Python
  package](https://umr-amap.github.io/canobsR/articles/canobspy-python.html)
- [Known issues and their
  solutions](https://umr-amap.github.io/canobsR/articles/Known-issues.html)
- [Reference: one page per
  function](https://umr-amap.github.io/canobsR/reference/index.html)

## Citation

Leblanc H., Tulet H., Ploton P. (2026). canobsR: multi-temporal
orthomosaics of long series of drone flights. R package version 1.0.0.
<https://github.com/umr-amap/canobsR>

`citation("canobsR")` gives the same reference.

## Licence, help

MIT licence. Questions and bugs:
<https://github.com/umr-amap/canobsR/issues>, with the output of
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md).
