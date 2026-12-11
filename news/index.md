# Changelog

## canobsR 1.0.0

First stable version, rewritten from the version before 1.0 (package
`canObsR`, 0.0.0.9000).

### The package is renamed: canObsR -\> canobsR

- Install with `remotes::install_github("umr-amap/canobsR")`, load with
  [`library(canobsR)`](https://umr-amap.github.io/canobsR/).
- The R package and the Python package `canobspy` (in `inst/python`) are
  installed together; the Python environment is installed by
  [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
  and checked by
  [`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md).
- Documentation and tutorials: <https://umr-amap.github.io/canobsR/>.

### The version before 1.0 is still available

Its last state is kept on the branch `legacy-v0` (tag `v0-legacy`) of
the repository:

``` r

remotes::install_github("umr-amap/canobsR@legacy-v0")   # package canObsR, library(canObsR)
```

Both cannot be installed in the same R library under different names
without care: canObsR and canobsR differ only by the case, which Windows
does not distinguish. Remove one before installing the other
(`remove.packages("canObsR")`).

### From the old functions to the new ones

| Before 1.0 (canObsR) | 1.0 (canobsR) |
|----|----|
| `detect_conda()` | [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md) (Python environment, OpenDroneMap with [`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md), Metashape with [`canobs_install_metashape()`](https://umr-amap.github.io/canobsR/reference/canobs_install_metashape.md)), [`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md) (checks) |
| `extr_dates()`, `create_files_architecture()` | [`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md) (folders, dates, images, cameras) and [`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md) (chunks of dates, folder of results); no folder structure to create |
| `generate_Mosa()` | [`suggest_settings()`](https://umr-amap.github.io/canobsR/reference/suggest_settings.md), [`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md), then [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md): long series in chunks, OpenDroneMap (default) or Metashape, resumed after an interruption |
| `align_Mosa()`, `apply_saved_matrix()` | [`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md): modes `"fixed"` (default, one reference), `"previous"`, `"nearest"`; methods `"local"` and `"global"`; one transformation per chunk, applied to its other mosaics; elevation models moved with their orthomosaic (`dem = TRUE`) |
| (none) | [`aggregate_mosaics()`](https://umr-amap.github.io/canobsR/reference/aggregate_mosaics.md): mosaics at 0.5 m on a common grid, with spectral indices ([`rgb_indices()`](https://umr-amap.github.io/canobsR/reference/rgb_indices.md)) |
| `extract_crownImages()` | [`extract_unit_windows()`](https://umr-amap.github.io/canobsR/reference/extract_unit_windows.md): a square image of each crown on each mosaic, for labelling; sub-folders and names set by a `layout` (e.g. one folder per species or per crown); selection by dates, ids or species; only the missing images are made when it is run again |
| `check_availableCrowns()`, `check_crownFile()`, `create_labelingFile()`, `create_nonNA_bbox()`, `extract_rgbValues()`, `merge_values()`, `pivot_Labels()`, `heatmap_Labels()`, `plot_signal()`, `shiny_labels()`, `shiny_visualisation()` | not in 1.0: the crowns, labels and phenological signals will be in a separate package; until then, use the version before 1.0 (`legacy-v0`) |

### Main changes

- **Long series**:
  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
  processes a series in chunks of dates (Time-SIFT), with a plan
  ([`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md):
  chunks, editable in R or as a CSV file; flight folders given by their
  full path; editable epoch, e.g. one mosaic for a flight on two days),
  a journal, the resumption of an interrupted chunk, a check of the free
  disk and a progressive cleaning of the projects.
- **OpenDroneMap** is the default engine (free; Windows, Linux, docker),
  installed by
  [`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md);
  its use of the GPU is checked by
  [`canobs_check_odm_gpu()`](https://umr-amap.github.io/canobsR/reference/canobs_check_odm_gpu.md).
- **Co-registration**:
  [`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
  on a reference (lidar model, orthophoto…), with a journal of the
  quality of each measure, the tie points, a map of the shifts (JPEG)
  and the provenance in the metadata of each file. The inputs are never
  modified.
- **Provenance**: versions (canobsR and its commit, OpenDroneMap or
  Metashape, AROSICS, GDAL) and settings in the journals and in the
  metadata of the GeoTIFF files (`terra::describe(file)`).
- **Known issues**: an article lists the problems met and their
  solutions:
  <https://umr-amap.github.io/canobsR/articles/Known-issues.html>.
