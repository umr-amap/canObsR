# Orthomosaics of a long series of drone flights

Makes one orthomosaic per date (and drone) for all the flights of a
plan, with the Time-SIFT method, chunk of dates by chunk of dates, with
OpenDroneMap (default) or Agisoft Metashape. The plan (the chunks of
dates) is made first by
[`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md),
and can be looked at and edited before:

    plan <- plan_mosaics(flights_dir, out_dir)
    generate_mosaics(plan)

Designed for long series (100 dates and more, hundreds of hectares at 5
cm) on a single computer:

- **resume**: each mosaic is recorded in `out_dir/journal.csv` as soon
  as it is made. Run the same command again after an interruption
  (crash, power cut, Esc): the mosaics already made are skipped, and an
  interrupted chunk restarts from its last finished step;

- **errors**: by default, a chunk that fails is recorded with its error
  and the next chunk starts (`on_error = "stop"` stops). Run the command
  again to retry the failed chunks only;

- **new flights**: add the new flight folders, run
  [`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)
  again (the chunks already planned are kept, the new dates make new
  chunks), then `generate_mosaics()`;

- **progress and report**: progress of the chunks with an estimated
  remaining time; a report at the end; the full output of each chunk in
  `out_dir/logs/`;

- **disk space**: the images are not copied. ODM needs them in its
  project folder: they are hard-linked there (no disk space used) if the
  project folder is on the same disk as the images, otherwise copied,
  one chunk at a time. Each project is deleted once its mosaics are made
  (option `keep_projects`).

Output folder: `orthomosaics/` (one GeoTIFF per epoch, e.g.
`20250101.tif`, `20250115_Matrice4E.tif`), `dem/` (if `keep_dem`),
`plan.csv`, `journal.csv`, `settings.json`, `logs/`, `projects/` (during
processing).

## Usage

``` r
generate_mosaics(
  plan,
  out_dir = NULL,
  engine = c("odm", "metashape"),
  resolution = 0.05,
  crs = "auto",
  keep_dem = FALSE,
  tmp_dir = NULL,
  n_cores = "auto",
  settings = NULL,
  flights_dir = NULL,
  ...
)
```

## Arguments

- plan:

  the plan of the chunks: the result of
  [`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)
  (or a data.frame edited from it), or the path of a plan in CSV (see
  the section Plan made or edited by hand of
  [`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)).
  A folder of flights is also accepted: it is then planned by
  [`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)
  with the options of the plan below.

- out_dir:

  character. Output folder of the series. Default: the one of the plan
  ([`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)),
  or the folder of the CSV file.

- engine:

  character. `"odm"` (OpenDroneMap, default) or `"metashape"` (licence
  needed).

- resolution:

  numeric. Pixel size of the mosaics, in metres.

- crs:

  character. Coordinate reference system of the mosaics, e.g.
  `"EPSG:32633"`. `"auto"` (default): the WGS 84 / UTM zone of the site,
  from the GPS positions of the images.

- keep_dem:

  logical. Also saves the elevation models (DSM), in `out_dir/dem` (ODM:
  computing time + 10-20 %).

- tmp_dir:

  character. Folder for the temporary files (tens of GB for large
  sites): on a disk with space. Default: `out_dir/_tmp`.

- n_cores:

  Threads of ODM: an integer, or `"auto"` (default): the processors
  minus a few left free for the computer, within the free memory: the
  SfM of a chunk needs about 1.4 GB per thread (feature detection) and
  uses at most 16 threads (more slow down its matching), the processing
  of each date much less memory (e.g. laptop with 28 processors and 18
  GB free: 11 and 25 threads). The choices are printed. Metashape
  manages its processors itself.

- settings:

  the result of
  [`suggest_settings()`](https://umr-amap.github.io/canobsR/reference/suggest_settings.md)
  (or a list of options): its settings are used for the arguments and
  options not given in the call.

- flights_dir:

  character. Folder of the flight folders, for a plan without the column
  `flights_dir`.

- ...:

  Advanced options, by name (an unknown name is an error); all have a
  default value, listed in the sections below: plan of the chunks, run,
  photogrammetry, resources.

## Value

Invisibly, the journal (data.frame, one row per epoch: `chunk`, `epoch`,
`status`, `started`, `minutes`, `file`, `message`).

## Options of the plan

Only used when `plan` is a folder of flights (see
[`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)):

- `chunk_size` (10): largest number of dates per chunk; the chunks of a
  drone have even sizes;

- `split_drones` (TRUE): one drone per chunk (drone = end of the folder
  name);

- `order` ("random"): `"random"` spreads the dates of each chunk over
  the whole series, `"chronological"` makes chunks of consecutive dates;

- `seed` (1): seed of the random order (the same plan for the same
  seed).

## Options of the run

- `chunks` (NULL: all): ids of the chunks to process, e.g.
  `c("chunk_001", "chunk_002")`;

- `on_error` ("continue"): a failed chunk is recorded and the next one
  starts; `"stop"` stops;

- `keep_projects` (FALSE): keeps the photogrammetric projects (otherwise
  each date is emptied as soon as its mosaic is made, and the project
  deleted at the end of the chunk);

- `project_dir` (`out_dir/projects`): folder of the photogrammetric
  projects; on the disk of the images, they are hard-linked instead of
  copied;

- `stage_dir` (NULL): local folder where the images of each chunk are
  copied (image files only) and processed, then deleted when the chunk
  is done: for images on a network drive;

- `site_name` (""): prefix of the file names, e.g. `"MBALMAYO"` gives
  `MBALMAYO_20250115.tif`;

- `overwrite` (FALSE): TRUE makes again the mosaics already made.

## Photogrammetry options

The two engines are set to do the same processing as far as possible
(same images and dates, same number of keypoints, depth maps at the same
image resolution, colour calibration on the same tie points); the
remaining differences come from the software.

- `downscale_factor_depth_map` (2): size of the depth maps: 1 (images at
  full size), 2 (half size: Metashape "High", ODM "ultra"), 4 (quarter:
  2 to 3 times faster, 4 times less memory, less detail in the 3D
  surface), 8, 16;

- `downscale_factor_alignement` (1): size of the images for the
  alignment (keypoints): 0 (highest), 1 (full size), 2, 4, 8;

- `keypoint_limit` (NULL: 10000 for ODM, 100000 for Metashape):
  keypoints per image for the alignment. On the test data, the
  co-registration between dates was the same with 10000 or 100000
  keypoints (2.2-2.3 cm);

- `tiepoint_limit` (10000): Metashape only, tie points kept per image;

- `calibrate_col` (TRUE): one gain per image and colour channel so that
  the tie points have the same colour in all the images where they are
  seen (brightness and white balance), see `color_gains.csv`;

- `calibrate_col_by` ("chunk"): `"chunk"`: all the images of all the
  dates together (colours harmonised inside and between the mosaics;
  part of the real changes between dates can be reduced); `"date"`: the
  images of each date together (the colour level of each date is kept);

- `calibrate_vignetting` (TRUE): ODM, with `calibrate_col`: also
  corrects the vignetting, per camera;

- `from_mesh` (FALSE): orthomosaics projected on the mesh instead of the
  elevation model (ODM: full 3D mesh);

- `data_type` ("RGB"), `sun_sensor` (FALSE): Metashape only, `"MS"` for
  multispectral images and calibration with the sun sensor;

- `check_dates` (TRUE): reports the folders whose images were taken on
  another day than the folder date (information only);

- `odm_path` (NULL): ODM launcher (`run.bat` on Windows, `run.sh` on
  Linux), image name with docker, image file with apptainer. Default:
  found by
  [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md);

- `odm_runner` ("auto": the ODM installed, else docker, else apptainer):
  `"native"`, `"docker"` (image `opendronemap/odm`, or
  `opendronemap/odm:gpu` with an NVIDIA GPU) or `"apptainer"` (clusters:
  `odm_path` = the `.sif` image);

- `odm_args` (NULL): other options passed to ODM, e.g.
  `c("--matcher-neighbors", "16")`;

- `odm_gpu_fix` (TRUE): Windows, renames the dummy `nvcuda.dll` of the
  ODM installer that hides the NVIDIA GPU.

## Options for the resources

- `max_memory_gb` ("auto": 75 % of the RAM, within the free memory):
  memory ODM may use, for the automatic choices;

- `parallel_epochs` ("auto"): dates of a chunk processed at the same
  time after its SfM, each with a share of the threads: as many as the
  free memory allows (about 3 GB + 0.27 GB per image of the largest
  date, depth maps at half size), at most one per 8 processors, one per
  1.5 GB of GPU memory, and as the free disk allows;

- `sfm_cores` ("auto"): threads of the SfM block, at most 16 (the
  matching of OpenSfM slows down beyond: on a 64-thread server, 18.9 min
  with 50 threads, 2.8 min with 16); an integer can only lower it;

- `monitor` (FALSE): TRUE records the use of the processors, RAM, GPU
  and disk every 5 s in `logs/resources_<chunk>.csv`, and prints a table
  per step of ODM.

## ODM

- only RGB images are handled for now;

- the folder defines the date: all the images of a folder make one
  mosaic, even if some were taken on another day (see
  [`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md));
  an error is raised if the same image file is found twice;

- after the SfM of the chunk, each date is processed in its own ODM
  project (dense matching, mesh, texture, orthophoto), checked to
  contain only the images of its date (see
  [`check_odm_epochs()`](https://umr-amap.github.io/canobsR/reference/check_odm_epochs.md));

- when the depth maps of a date do not fit in memory to be fused at
  once, ODM fuses them by parts (same depth maps, slower); a larger
  Windows page file avoids it;

- the orthomosaics have the format of Metashape: 3 bands (RGB),
  white (255) background, pixel size `resolution`, coordinate system
  `crs`;

- a summary is printed after each chunk (cameras, images aligned per
  date, parts of the SfM block, colours, time per date), from
  `logs/report_<chunk>.json`.

The Time-SIFT method: Feurer D., Vinatier F. (2018), ISPRS Journal of
Photogrammetry and Remote Sensing 146, 495-506,
[doi:10.1016/j.isprsjprs.2018.10.016](https://doi.org/10.1016/j.isprsjprs.2018.10.016)
.

## Examples

``` r
if (FALSE) { # \dontrun{
plan <- plan_mosaics("D:/bouamir/1_flights", "D:/bouamir/2_mosaics")
plan                                   # look at the chunks (edit them if needed)
generate_mosaics(plan)
# after an interruption: the same command; after new flights: plan_mosaics() again, then generate_mosaics()
# a plan edited in a spreadsheet
generate_mosaics("D:/bouamir/2_mosaics/plan.csv")
# advanced options
generate_mosaics(plan, keep_dem = TRUE, tmp_dir = "E:/tmp", keypoint_limit = 20000)
} # }
```
