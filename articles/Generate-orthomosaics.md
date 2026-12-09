# Orthomosaics of a long series of flights

This tutorial makes one orthomosaic per date for all the drone flights
of a site, from a few dates to several hundreds, with
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md).
It assumes canobsR is installed
([`vignette("Installation-guide")`](https://umr-amap.github.io/canobsR/articles/Installation-guide.md)).

## The method in two sentences

**Time-SIFT** ([Feurer & Vinatier
2018](https://doi.org/10.1016/j.isprsjprs.2018.10.016)) computes the
camera positions of several dates **together**, in one photogrammetric
block: the mosaics of these dates are then consistent with each other,
without ground control points. A block of 100 dates would not fit in
memory, so the dates are processed by **chunks** of about ten dates; the
small shifts left between chunks are corrected afterwards by
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
([`vignette("Align-orthomosaics")`](https://umr-amap.github.io/canobsR/articles/Align-orthomosaics.md)),
and
[`aggregate_mosaics()`](https://umr-amap.github.io/canobsR/reference/aggregate_mosaics.md)
makes light 50 cm versions with spectral indices
([`vignette("Aggregate-mosaics")`](https://umr-amap.github.io/canobsR/articles/Aggregate-mosaics.md)).

## 1. Organise the flights

canobsR finds the date and the drone of each flight **in the name of its
folder**: this is the only convention to follow. A site is organised as
follows (the folders after `1_flights` are made by canobsR; the names
are suggestions):

    D:/bouamir/                          one folder per site
      1_flights/                         flights_dir: one subfolder per flight
        RGB_20220427/                    <prefix>_<YYYYMMDD>: flight of the main drone of the site
          DJI_0001.JPG ...               images (subfolders allowed)
        RGB_20220511/
        RGB_20220525/
        RGB_20220525_Matrice4E/          <prefix>_<YYYYMMDD>_<drone>: flight of another drone
        notes/                           no date in the name: ignored
      2_mosaics/                         out_dir of generate_mosaics()
        orthomosaics/                    20220427.tif, 20220511.tif, ..., 20220525_Matrice4E.tif
        plan.csv, journal.csv, logs/ ...
      3_aligned/                         out_dir of align_mosaics()
      4_mosaics_50cm/                    out_dir of aggregate_mosaics()

Rules of the flight folder names:

- **Date**: `YYYYMMDD` anywhere in the name; the prefix (`RGB`, `MS`,
  the site name…) is free. The date of the folder is the date of the
  mosaic, whatever the EXIF dates of the images (a flight interrupted by
  rain and finished the next day stays one mosaic).
- **Drone**: what follows the date names the drone (`_Matrice4E`,
  `_M3T`…). **No suffix = the main drone of the site** (for example the
  Mavic 2 Pro used since the start of the series): there is nothing to
  rename in an existing series. Each date and drone gives one mosaic,
  named `<date>[_<drone>]`: two drones flown the same day give
  `20220525.tif` and `20220525_Matrice4E.tif`.
- One folder per flight. Two folders with the same date and drone
  (e.g. a site flown in two parts) make one mosaic.
- One folder = the images of **one mosaic**: no copies of images in
  other folders, no images of another date. Data must be clean before
  processing;
  [`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md)
  (next step) finds the duplicates and the folders whose images were
  taken on several days.
- Avoid spaces and accents in the paths (some photogrammetry tools fail
  with them).

canobsR never moves, renames or modifies the flight folders. If they are
organised otherwise (e.g. in one folder per sector of the site), they do
not need to be reorganised: give the **full path** of each flight folder
in a plan made by hand (section *Change the plan*).

## 2. Check the flights

``` r

library(canobsR)
flights_dir <- "D:/bouamir/1_flights"
chk <- check_flights(flights_dir)
chk$folders[chk$folders$status != "ok", ]
```

[`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md)
reads the EXIF of all the images and points out, per folder, images
taken on another day than the folder date, images without GPS position,
and images found twice (in two folders, for example). It also reads the
camera of the images (`chk$cameras`), and warns when a folder named as
the main drone holds another camera than the other folders: it would be
processed in the same chunks (add the drone at the end of its name to
process it apart). It changes nothing.

## 3. Settings for this computer

The best settings depend on the computer (processors, memory, GPU, free
disk) and on the data (number of dates, images per date).
[`suggest_settings()`](https://umr-amap.github.io/canobsR/reference/suggest_settings.md)
measures both, estimates the time, memory and disk needed for several
chunk sizes, with low and high bounds, and suggests the settings:

``` r

s <- suggest_settings(flights_dir, out_dir = "D:/bouamir/2_mosaics")
```

    COMPUTER  28 processors, one core 0.62 s (verzy 1.72, recent laptop 0.63; lower is faster)
              RAM 34 GB (17 free, 14 for ODM), virtual memory 41 GB; GPU NVIDIA RTX 2000 Ada (8 GB)
              disk: 63 GB free in D:/bouamir/2_mosaics
    DATA      3 flights, 3 dates, 133 images; megapixels 20
    ESTIMATES (ODM, quality "default"; hours per chunk of the largest drone, days for the whole series)
        dates chunks images hours/chunk days/series disk GB RAM SfM RAM date dates tiled fits
            3      1    133 1 (0.8-1.4)   0 (0-0.1)      36       9       19           0  yes <--
    SETTINGS  plan_mosaics(flights_dir, out_dir, settings = s), then generate_mosaics(plan, settings = s), or:
              chunk_size = 3, downscale_factor_depth_map = 2, n_cores = "auto", parallel_epochs = "auto", ...

The estimates come from a model fitted on the measures of the package on
a laptop and a server (from 133 to 5115 images per chunk): take them as
orders of magnitude. The notes explain what limits the computer (disk,
memory, time) and what to do. The object can be given to
`plan_mosaics(..., settings = s)` (chunk size) and to
`generate_mosaics(plan, settings = s)`: its settings are used for what
is not given in the call.

## 4. Plan the chunks

### What a chunk changes

All the dates of a chunk are aligned together in one photogrammetric
block: their mosaics overlay to about **2 cm** (2.1 to 2.4 cm between
dates on the test data, whatever the settings). Two chunks are two
independent blocks, placed by the GPS of the drone: they can be shifted
by **decimetres to metres** (1.8 m between two chunks of the test data),
with a small local deformation.
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
brings all the chunks onto one geometry, to about the precision of
AROSICS at 0.5 m (5 to 8 cm)
([`vignette("Align-orthomosaics")`](https://umr-amap.github.io/canobsR/articles/Align-orthomosaics.md)).
So:

- **more dates per chunk**: more dates consistent at 2 cm, fewer chunk
  boundaries to correct; but more memory and a longer SfM per chunk (the
  matching grows faster than the number of images), and a failed chunk
  costs more;
- **fewer dates per chunk**: lighter chunks, more boundaries left to
  [`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md).

The default, `chunk_size = 10`, suits sites of a few hundred images per
date on a computer with 32 GB or more.

### Make the plan and look at it

[`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)
makes the plan, writes it in `out_dir/plan.csv` and returns it: look at
it before processing anything.

``` r

out_dir <- "D:/bouamir/2_mosaics"
plan <- plan_mosaics(flights_dir, out_dir, chunk_size = 15)   # or settings = s (suggest_settings())
plan
```

    Plan of 30 dates (9120 images) in 2 chunks -> D:/bouamir/2_mosaics
         chunk      drone dates images    first     last
     chunk_001 main drone    15   4580 20220427 20250910
     chunk_002 main drone    15   4540 20220511 20251008

``` r

# images and period of each chunk
aggregate(n_images ~ chunk, plan, sum)
tapply(plan$date, plan$chunk, range)
# dates per chunk and year
table(plan$chunk, substr(plan$date, 1, 4))
```

The plan has one row per flight folder: `chunk`, `epoch` (name of the
mosaic), `date`, `drone`, `folder`, `n_images`, `flights_dir`
(`as.data.frame(plan)`). It is then given to `generate_mosaics(plan)`.

How the dates are shared out:

- **Chunks of even sizes**: the number of chunks is
  `ceiling(dates / chunk_size)`, and the dates are shared evenly between
  them. 30 dates with `chunk_size = 10` give 3 chunks of 10; with
  `chunk_size = 12`, also 3 chunks of 10 (not 12 + 12 + 6); with
  `chunk_size = 15`, 2 chunks of 15.
- **Random order** (default, `order = "random"`, the same plan for the
  same `seed`): each chunk takes dates from the whole series (all
  seasons, all years). Every chunk then faces the same variety of
  conditions (leaves, light, haze), and each season is covered by
  several chunks, which helps
  [`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md):
  consecutive dates often belong to different chunks, and every chunk
  boundary is measured between dates close in time.
- **Chronological order** (`order = "chronological"`): chunks of
  consecutive dates (the 10 first, the 10 next…). The mosaics of a
  period are consistent at 2 cm, but the chunks meet at few dates, and a
  chunk of the dry season only may match less well.
- **One drone per chunk** (default): different cameras in one block
  degrade the colour calibration and the matching. The dates of each
  drone are planned separately (`split_drones = FALSE`: mixed chunks,
  with a warning).

### Change the plan

The plan can be edited, in R or as a CSV file in a spreadsheet, **before
the chunks concerned are processed**:

``` r

plan$chunk[plan$epoch == "20230105"] <- "chunk_002"          # move a date to another chunk
generate_mosaics(plan)

# or: edit plan.csv (or make your own: columns chunk and path), then
generate_mosaics("D:/bouamir/2_mosaics/plan.csv")
```

- **Flight folders anywhere**: a plan made by hand needs two columns,
  `chunk` and `path`, the full path of each flight folder. The folders
  can be in several places (e.g. one folder per sector), and two of them
  can have the same name. In a spreadsheet:

      chunk,path
      chunk_001,D:/paracou/sector_P1/2023/RGB_20230328
      chunk_001,D:/paracou/sector_P2/2023/RGB_20230328
      chunk_001,D:/paracou/sector_P1/2024/RGB_20241210

- **Epoch of a folder** (the name of its mosaic): by default the date
  (and drone) of its name. The column `epoch` can be edited: the date
  `YYYYMMDD` of the mosaic, optionally followed by `_<drone>`. Folders
  with the same epoch make one mosaic and must be in the same chunk.
  Example: a flight started on 27 March and finished the next day, in
  two folders `RGB_20230327` and `RGB_20230328`, for one mosaic:

  ``` r

  plan$epoch[plan$folder == "RGB_20230328"] <- "20230327"
  plan$chunk[plan$epoch == "20230327"] <- plan$chunk[plan$folder == "RGB_20230327"]
  generate_mosaics(plan)
  ```

  The epochs edited are kept when
  [`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)
  is run again for new flights.

- **Another chunk size** for dates not processed yet:
  `plan_mosaics(flights_dir, out_dir, chunk_size = 8, overwrite = TRUE)`
  plans all the dates again. Do it before the first run; afterwards,
  edit the rows of the chunks not processed yet instead, so that the
  plan keeps saying which chunk each mosaic comes from
  ([`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
  uses it).

- **Some chunks only**:
  `generate_mosaics(plan, chunks = c("chunk_001", "chunk_002"))`.

- **Two computers**: make the plan once, copy `plan.csv` into the
  `out_dir` of each computer, and give each its chunks (`chunks = ...`).
  Then put all the mosaics in one `orthomosaics` folder, next to the
  same `plan.csv`, for
  [`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md).

### New flights

Run
[`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)
again with the same `out_dir`: the chunks of the plan are kept as they
are, and the new dates are planned in **new chunks** (in the random
order, of even sizes up to `chunk_size`). A new folder of a date already
planned (a second part of the site, for example) joins the chunk of that
date; if the mosaic of that date is already made, it is not made again:
delete it from `orthomosaics` to have its chunk processed again with the
new images.

A single new date makes a chunk of one date: its mosaic is made and
aligned like the others, but without the 2 cm consistency of Time-SIFT
with other dates. For a series that grows by one flight at a time, it is
better to wait for a few new dates (3 to 5) before planning them.

## 5. Make the mosaics

``` r

generate_mosaics(plan)                    # or generate_mosaics(plan, settings = s)
```

That is all. With the default settings:

| Setting | Default |  |
|----|----|----|
| `engine` | `"odm"` | OpenDroneMap; `"metashape"` with a Metashape licence |
| `resolution` | `0.05` | pixel size, metres |
| `crs` | `"auto"` | UTM zone of the site, from the GPS positions of the images (e.g. EPSG:32633) |
| `keep_dem` | `FALSE` | `TRUE` also saves the elevation models in `out_dir/dem` |
| `tmp_dir` | `out_dir/_tmp` | temporary files (tens of GB for large sites): put it on a disk with space |
| `n_cores` | `"auto"` | threads of ODM: processors minus a few, limited by the memory (see below) |

What it prints:

    ====================================================================================================
    generate_mosaics(): 104 dates in 11 chunks (D:/bouamir/1_flights)
      -> D:/bouamir/2_mosaics
    ====================================================================================================
    crs: EPSG:32633 (WGS 84 / UTM zone 33N), from the GPS positions of 312 images (median lat 3.21, lon 13.05)
    engine odm, 0.05 m, EPSG:32633
      Matrice4E: 6 dates, 1823 images, 1 chunk(s)
      dates per chunk: 6 to 10
    0/104 mosaics already made; 11 chunk(s) to process
    ====================================================================================================
    [##########--------------------] 4/11 chunks   chunk_005: 10 dates, 3104 images (main drone)   remaining time: 31.5 h
    ====================================================================================================
      ... (ODM steps)
    [OK] chunk_005: 10 mosaic(s) in 4.4 h

and a report at the end. The results, in `out_dir`:

    orthomosaics/   20220427.tif, 20220511.tif, ..., 20220525_Matrice4E.tif  (versions and settings in their metadata: terra::describe(file))
    dem/            (keep_dem = TRUE)
    plan.csv        chunks of dates
    journal.csv     one row per mosaic: chunk, status (done / failed), time, error message, versions (canobsR, engine)
    settings.json   settings of the series (engine, resolution, crs, ...)
    logs/           full output of each chunk

## 6. Interruptions, errors, new flights: run the same command again

``` r

plan <- plan_mosaics(flights_dir, out_dir)   # the same plan, with the new flights if there are some
generate_mosaics(plan)
```

- **After an interruption** (crash, power cut, Esc, computer needed for
  something else): the mosaics already made are skipped (`journal.csv`),
  and an interrupted chunk restarts from its last finished step (its
  project was kept).
- **After errors**: a chunk that fails is recorded with its error, and
  the next chunk starts. Running the command again retries the failed
  chunks only. `on_error = "stop"` stops at the first error instead.
- **New flights**: add their folders and run the command again: they are
  planned in new chunks, and only they are processed.

The settings of the series (resolution, crs, …) are saved at the first
run; a later run with other settings warns that the mosaics already made
keep the previous ones (`overwrite = TRUE` makes them again).

## 7. Large sites on one computer

- **Disk space**: the images are never copied by default. ODM needs them
  in its project folder: they are *hard-linked* there (no disk space
  used) when the project folder (`out_dir/projects`, or the option
  `project_dir`) is **on the same disk as the images**; otherwise they
  are copied, one chunk at a time. During a chunk, the project holds the
  SfM block of all its dates (about 45 MB per image, until the end of
  the chunk) and the dates being processed (about 0.35 GB per image with
  the default depth maps: colour-corrected images, depth maps, point
  cloud, mesh; measured on 5115 images of 20 Mpx); each date is emptied
  as soon as its mosaic is made, and the project is deleted at the end
  of the chunk (`keep_projects = TRUE` keeps everything). Before each
  chunk,
  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
  prints the disk it needs and stops if it is not free; the dates
  processed at the same time are limited by the free disk too. With
  `monitor = TRUE`, the free space is recorded every 5 s
  (`logs/resources_<chunk>.csv`).

- **Images on a network drive**: ODM reads each image several times;
  `stage_dir = "E:/stage"` copies the images (image files only) of each
  chunk to a local disk, processes the chunk there, and deletes them
  when its mosaics are made. An interrupted chunk keeps them: the images
  already copied are not copied again.

  ``` r

  plan <- plan_mosaics("X:/drone/Mbalmayo", "E:/Mbalmayo/mosaics")
  generate_mosaics(plan, stage_dir = "E:/Mbalmayo/stage", tmp_dir = "E:/Mbalmayo/stage/tmp",
                   chunks = c("chunk_001", "chunk_002"))
  ```

- **Processors and memory**: with `n_cores = "auto"`, ODM uses the
  processors minus a few left free for the computer, within the memory
  available (85 % of the RAM free at the start, at most 75 % of the RAM;
  option `max_memory_gb`). Two values are used: the alignment of the
  chunk (SfM) needs about 1.4 GB per thread for the feature detection
  (on a laptop with 28 processors and 18 GB free: 11 threads; more
  threads saturated the RAM and froze the computer), and uses at most 16
  threads, because its matching slows down with more (on a server with
  64 threads: 18.9 min with 50 threads, 2.8 min with 16); the processing
  of each date (dense matching, meshing) uses the same memory whatever
  the threads (all usable processors: 25 on the laptop). The choices are
  printed (`ODM threads, SfM block: ...`, `ODM threads, epochs: ...`).
  **Close the heavy programs** (browser, other sessions) before a long
  run: their memory is not available to ODM. After the SfM of a chunk,
  its dates are independent: on a computer with enough memory, several
  are processed at the same time (option `parallel_epochs`, “auto”:
  about 3 GB + 0.27 GB per image of the largest date each; 1 on a laptop
  with 34 GB, 3-4 on a server with 100 GB), which uses the GPU and the
  processors much better (each date alone leaves them idle half of the
  time). If the dense matching still runs out of memory (GPU memory of a
  laptop, for instance), the date is automatically processed again on
  the processor with half of the threads (same result, slower). Further
  options: `n_cores = 8`, or `downscale_factor_depth_map = 4` (depth
  maps at 1/4 of the image size: 0.5 GB per thread, less detailed
  surface), or fewer dates per chunk (`chunk_size = 6`; for a new plan:
  `plan_mosaics(..., overwrite = TRUE)`).

- **Time**: indicatively, 3 dates (133 images, 45 ha) in one chunk:

  | Computer | default settings | `downscale_factor_depth_map = 4` |
  |----|----|----|
  | laptop, i7-13850HX (28 threads), 34 GB, RTX 2000 Ada, “Best performance” | 48 min | 20 min |
  | server, 2 x Xeon Silver 4216 (64 threads), 100 GB, Quadro RTX 6000 | 96 min | 43 min |

  With the Windows energy saver on, the laptop took about 2 h. Without
  an NVIDIA GPU, the dense matching is 3 to 4 times slower. More
  processors do not mean faster: the cores of the server are about 3
  times slower than those of the recent laptop, and several steps of ODM
  use few of them; its memory lets it process several dates at the same
  time (`parallel_epochs`). For the same 3 dates, Metashape 2.3 took 64
  min on the server.

- **Some chunks only**: `chunks = c("chunk_001", "chunk_002")`, for
  example to share the work between computers (same `out_dir` on a
  shared disk is not advised: give each computer its own `out_dir`).

## 8. Servers

- **Disks**: give the processing a disk with space (`tmp_dir`,
  `stage_dir`, `out_dir`, `project_dir`): the system disk of a server is
  often small, and Windows also needs free space there.
- **Virtual memory (Windows)**: when the depth maps of a date do not fit
  in memory to be fused at once, ODM fuses them by parts: the same depth
  maps, but about 1.5 h more per date of 500 images on our server.
  Windows refuses memory beyond the RAM plus its page file: a large page
  file on a disk with space (ask the administrator) lets ODM fuse in one
  go.
  [`suggest_settings()`](https://umr-amap.github.io/canobsR/reference/suggest_settings.md)
  predicts the dates fused by parts.
- **Power plan (Windows Server)**: the plan “High performance” is
  advised;
  [`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
  notes when a computer without battery uses the “Balanced” plan.
- **Many slow cores**: the cores of a server are often slower than those
  of a recent laptop, and several steps of ODM use few of them: a server
  gains by its memory (several dates at the same time, larger dates)
  more than by its processors. Two computers can share a series: the
  same `plan.csv` in the `out_dir` of each, and `chunks = ...`.

## 9. Engines and advanced options

`engine = "odm"` (default) is free and runs on Windows, Linux (docker or
native) and macOS (docker). `engine = "metashape"` needs a licence
([`canobs_install_metashape()`](https://umr-amap.github.io/canobsR/reference/canobs_install_metashape.md)).
Both chains are set to give comparable results: same Time-SIFT logic,
colour calibration of the images on the tie points of the block (white
balance per image, vignetting per camera), same resolution and
projection.

The other settings are advanced options of
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md),
documented in
[`?generate_mosaics`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md),
for example:

``` r

generate_mosaics(plan, keep_dem = TRUE, tmp_dir = "E:/tmp", keypoint_limit = 20000,
                 calibrate_col_by = "date")
```

A misspelt option is an error, not silently ignored. All the options and
their default values are listed in
[`?generate_mosaics`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md).
