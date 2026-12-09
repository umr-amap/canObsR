# Suggest the settings of generate_mosaics() for a computer and a series of flights

Measures the computer it runs on (processors, speed of one core, RAM,
virtual memory, NVIDIA GPU, free disk, network drives) and reads the
flight folders (dates, images per date, cameras, drones), then
estimates, with a model built on the measures of the package on a laptop
and a server (November 2026), the time, memory and disk needed for
several chunk sizes. It prints a summary, the suggested settings and
draws the estimates; the result can be given to
[`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)
and
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
(`settings = `), or the settings typed by hand.

The estimates are indicative (low and high bounds: about -25 % / +40 %,
wider for blocks larger than those measured): they are for ODM;
Metashape is usually faster for the SfM of large blocks.

## Usage

``` r
suggest_settings(
  flights_dir,
  out_dir = NULL,
  stage_dir = NULL,
  quality = c("default", "fast"),
  dates_per_chunk = 10,
  max_days_per_chunk = 4,
  plot = TRUE,
  benchmark = TRUE
)
```

## Arguments

- flights_dir:

  character. Folder with one subfolder per flight (as for
  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)).

- out_dir:

  character. Folder of the results (to check its free disk). NULL: not
  checked.

- stage_dir:

  character. Local folder where the images of each chunk would be copied
  (see
  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)):
  suggested automatically if `flights_dir` is on a network drive.

- quality:

  `"default"` (depth maps at half the image size) or `"fast"` (1/4: 2 to
  3 times faster for the dates, same geometry measured, less detail in
  the 3D surface).

- dates_per_chunk:

  integer. Number of dates per chunk wanted (more dates: more mosaics
  consistent together, fewer chunks to align, but longer and heavier
  chunks). The largest chunk size up to it that fits the computer is
  suggested.

- max_days_per_chunk:

  numeric. Longest time accepted for one chunk (high estimate), in days.

- plot:

  logical. Draws the estimates.

- benchmark:

  logical. Measures the speed of one core (3 s).

## Value

An object of class `canobs_settings` (printed as a summary): `settings`
(list of arguments for
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md):
`chunk_size`, `downscale_factor_depth_map`, `n_cores`,
`parallel_epochs`, `sfm_cores`, `stage_dir`, `tmp_dir`), `machine`,
`data` (one row per flight folder), `drones` (one row per drone),
`options` (estimates for each chunk size), `notes`.

## Examples

``` r
if (FALSE) { # \dontrun{
s <- suggest_settings("X:/drone/Mbalmayo", out_dir = "E:/Mbalmayo/mosaics", stage_dir = "E:/Mbalmayo/stage")
plan <- plan_mosaics("X:/drone/Mbalmayo", "E:/Mbalmayo/mosaics", settings = s)
generate_mosaics(plan, settings = s, chunks = "chunk_001")
} # }
```
