# Check that the ODM projects of a Time-SIFT run do not mix dates

Checks, for each date (epoch) of a Time-SIFT run made with
`generate_mosaics(engine = "odm")`, that the ODM project of this date
only refers to images of this date. All the files that list images are
read: image folders, OpenSfM reconstructions, list of cameras used for
the texturing (orthomosaic), OpenMVS scene, tracks, ODM report. The
images are renamed `<date>__<original name>` by
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md),
so the date of every image is known.

[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
already runs this check after each date and stops if a problem is found.
This function is for the projects kept with `keep_projects = TRUE`
(`out_dir/projects/<chunk>`).

## Usage

``` r
check_odm_epochs(out_dir_project, verbose = TRUE)
```

## Arguments

- out_dir_project:

  character. Folder of the ODM project of a chunk, e.g.
  `out_dir/projects/chunk_001` (kept with `keep_projects = TRUE`).

- verbose:

  logical. Prints the result for each date.

## Value

A data.frame with one row per date: `ok` is FALSE if an image of another
date was found in a file that decides which images are used for the
point cloud, the texture or the orthomosaic (`critical`); `other` lists
the other files (sparse points, GSD estimate, report) where images of
other dates were found. The details are also written in
`epochs_check.json` in `out_dir_project`.

## Examples

``` r
if (FALSE) { # \dontrun{
check_odm_epochs("D:/my_data/2_odm_projects")
} # }
```
