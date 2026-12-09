# Plan the processing of a long series of flights in chunks of dates

Time-SIFT processes several dates together (one photogrammetric block),
which makes their mosaics consistent with each other; but a block of 100
dates would not fit in memory. The dates of a site are therefore
processed by chunks of `chunk_size` dates. `plan_mosaics()` decides
these chunks, writes them in `out_dir/plan.csv` and returns the plan,
which is then given to
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md):

    plan <- plan_mosaics(flights_dir, out_dir)     # look at it, edit it if needed
    generate_mosaics(plan)

The plan is a table with one row per flight folder; it can be edited (in
R, or `plan.csv` in a spreadsheet) or made by hand, before its chunks
are processed: see section Plan made or edited by hand.

- **Drones**: by default, a chunk only contains flights of the same
  drone (cameras with different colours and geometry in one block
  degrade the colour calibration and the matching).
  `split_drones = FALSE` allows mixed chunks (with a warning).

- **Order**: `"random"` (default) spreads the dates of each chunk over
  the whole period (seasons, years), so that every chunk contains varied
  conditions; `"chronological"` makes chunks of consecutive dates.

- **New flights**: when the plan already exists, the chunks already
  planned are kept as they are, and the new dates make new chunks: run
  `plan_mosaics()` again, then
  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md).

The flight folders are named `<prefix>_<YYYYMMDD>[_<drone>]`, e.g.
`RGB_20250101` (main drone of the site) and `RGB_20250115_Matrice4E`. A
mosaic is made for each epoch: by default the date of the folder name,
followed by the drone if the folder names one (`20250101`,
`20250115_Matrice4E`). All the images of a folder make one mosaic,
whatever the dates of the images (a flight finished the next day, e.g.
after rain, gives one mosaic):
[`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md)
reports the folders whose images were taken on several days. The column
`epoch` of the plan can be edited (see below).

The flight folders are never moved, renamed or modified: the plan only
refers to them (column `path`).

## Usage

``` r
plan_mosaics(
  flights_dir,
  out_dir,
  chunk_size = 10L,
  split_drones = TRUE,
  order = c("random", "chronological"),
  seed = 1L,
  overwrite = FALSE,
  settings = NULL
)
```

## Arguments

- flights_dir:

  character. Folder with one subfolder per flight (see
  [`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md)).

- out_dir:

  character. Output folder of the series (the plan is written in
  `out_dir/plan.csv`).

- chunk_size:

  integer. Maximum number of dates per chunk.

- split_drones:

  logical. Never mix drones in a chunk.

- order:

  character. `"random"` or `"chronological"`.

- seed:

  integer. Seed of the random order (same plan when run again).

- overwrite:

  logical. Plans again all the dates (the chunks already planned are not
  kept).

- settings:

  the result of
  [`suggest_settings()`](https://umr-amap.github.io/canobsR/reference/suggest_settings.md):
  its `chunk_size` is used if `chunk_size` is not given.

## Value

The plan (class `canobs_plan`, printed as a summary per chunk): a
data.frame with one row per flight folder: `chunk`, `epoch` (name of the
mosaic), `date` and `drone` (of the epoch), `folder`, `n_images`,
`flights_dir`, `path` (full path of the flight folder). Its folder of
results is kept (`attr(plan, "out_dir")`).

## Plan made or edited by hand

[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
takes the plan as an R table or as the path of a CSV file. Only two
columns are needed: `chunk` (any name) and `path` (full path of the
flight folder). The flight folders can then be anywhere, e.g. in the
folders of several sectors of a site, without reorganising them; two of
them can have the same name. Instead of `path`, `folder` (name of the
flight folder) and `flights_dir` (folder that contains it, as a column
or given to
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md))
are also accepted. The other columns are filled from the folders:
`epoch`, `date`, `drone`, `n_images`.

**Epoch**: by default the date (and drone) of the folder name. A value
given in the column `epoch` replaces it: the date `YYYYMMDD` of the
mosaic, optionally followed by `_<drone>`. Several folders of the same
epoch make one mosaic, and must be in the same chunk; e.g. a flight
started on 27/03 and finished on 28/03 in two folders `RGB_20230327` and
`RGB_20230328`: epoch `20230327` for both, one mosaic `20230327`. The
epochs edited are kept when `plan_mosaics()` is run again (new flights).
Edit only the chunks not processed yet: the chunks already processed
keep their mosaics.

    plan <- plan_mosaics(flights_dir, out_dir)
    plan$chunk[plan$epoch == "20230105"] <- "chunk_002"      # move a date to another chunk
    plan$epoch[plan$folder == "RGB_20230328"] <- "20230327"   # one mosaic with the folder of the day before,
    plan$chunk[plan$epoch == "20230327"] <- plan$chunk[plan$folder == "RGB_20230327"]   # in the same chunk
    generate_mosaics(plan)

    generate_mosaics("D:/site/my_plan.csv", out_dir)         # a plan made in a spreadsheet (columns chunk, path)

## Examples

``` r
if (FALSE) { # \dontrun{
plan <- plan_mosaics("D:/bouamir/1_flights", "D:/bouamir/2_mosaics", chunk_size = 8)
plan                       # chunks, dates, images, period
generate_mosaics(plan)
} # }
```
