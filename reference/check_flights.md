# Check the drone image folders before processing

Reads the EXIF of all the images of `path_in` (one subfolder per date,
e.g. `RGB_20250101`) and reports, for each subfolder, the days on which
the images were taken, the first and last shot, the camera (EXIF make
and model), the images without GPS tags and the image files found twice.
Nothing is changed and no error is raised: it is a check to run before
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md).

**Drones.**
[`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)
puts each drone in its own chunks, and recognises the drone from the end
of the folder name (`RGB_20250115_M4E`: drone "M4E"; `RGB_20250115`:
main drone). `check_flights()` compares the folder names with the
cameras of the images, and warns when a folder named as the main drone
(or as another drone) contains another camera than the other folders of
that name: it would be processed in the same chunks. Rename the folder
(add the drone at the end) to process it apart, or keep it to process
the cameras together (the colour gains are then computed for all the
images together, and the vignetting per camera).

The subfolder defines the date: in
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md),
all the images of a subfolder make one mosaic, even if some of them were
taken on another day (e.g. a flight interrupted by rain and finished the
next day). `check_flights()` only points out these cases, so that they
can be checked.

## Usage

``` r
check_flights(
  path_in,
  folder_names = NULL,
  check_duplicates = TRUE,
  verbose = TRUE
)
```

## Arguments

- path_in:

  character. Folder with one subfolder per date.

- folder_names:

  character. Subfolders to check (all by default).

- check_duplicates:

  logical. Looks for identical image files (reads the beginning of each
  file).

- verbose:

  logical. Prints the folders to check.

## Value

A list of two data.frames:

- `folders`: one row per subfolder: `folder_date` (date in the folder
  name), `drone` (end of the folder name, "" for the main drone),
  `camera` (camera of most images), `epoch` (name of the mosaic, NA if
  the folder is ignored), `n_images`, `exif_days` (days found in the
  EXIF, with the number of images), `n_days`, `first_shot`, `last_shot`,
  `n_duplicates`, `n_no_gps`, `status` ("ok", "check" or "ignored") and
  `notes`;

- `images`: one row per image: `folder`, `file`, `folder_date`,
  `exif_datetime`, `exif_day`, `gps`, `camera`, `duplicate_of`;

- `cameras`: one row per camera and drone name: `camera`, `drone`,
  `n_folders`, `n_images`, `first`, `last` (dates).

## Examples

``` r
if (FALSE) { # \dontrun{
chk <- check_flights("D:/my_data/rawData")
chk$folders[chk$folders$status != "ok", ]
} # }
```
