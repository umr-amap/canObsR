# canobsR 1.0.0

First stable version, rewritten from the version before 1.0 (package `canObsR`, 0.0.0.9000).

## The package is renamed: canObsR -> canobsR

* Install with `remotes::install_github("umr-amap/canobsR")`, load with `library(canobsR)`.
* The R package and the Python package `canobspy` (in `inst/python`) are installed together; the Python
  environment is installed by `canobs_setup()` and checked by `canobs_sitrep()`.
* Documentation and tutorials: <https://umr-amap.github.io/canobsR/>.

## The version before 1.0 is still available

Its last state is kept on the branch `legacy-v0` (tag `v0-legacy`) of the repository:

```r
remotes::install_github("umr-amap/canobsR@legacy-v0")   # package canObsR, library(canObsR)
```

Both cannot be installed in the same R library under different names without care: canObsR and canobsR differ
only by the case, which Windows does not distinguish. Remove one before installing the other
(`remove.packages("canObsR")`).

## From the old functions to the new ones

| Before 1.0 (canObsR) | 1.0 (canobsR) |
|---|---|
| `detect_conda()` | `canobs_setup()` (Python environment, OpenDroneMap with `canobs_install_odm()`, Metashape with `canobs_install_metashape()`), `canobs_sitrep()` (checks) |
| `extr_dates()`, `create_files_architecture()` | `check_flights()` (folders, dates, images, cameras) and `plan_mosaics()` (chunks of dates, folder of results); no folder structure to create |
| `generate_Mosa()` | `suggest_settings()`, `plan_mosaics()`, then `generate_mosaics()`: long series in chunks, OpenDroneMap (default) or Metashape, resumed after an interruption |
| `align_Mosa()`, `apply_saved_matrix()` | `align_mosaics()`: modes `"fixed"` (default, one reference), `"previous"`, `"nearest"`; methods `"local"` and `"global"`; one transformation per chunk, applied to its other mosaics; elevation models moved with their orthomosaic (`dem = TRUE`) |
| (none) | `aggregate_mosaics()`: mosaics at 0.5 m on a common grid, with spectral indices (`rgb_indices()`) |
| `extract_crownImages()` | `extract_unit_windows()`: a square image of each crown on each mosaic, for labelling; sub-folders and names set by a `layout` (e.g. one folder per species or per crown); selection by dates, ids or species; only the missing images are made when it is run again |
| `check_availableCrowns()`, `check_crownFile()`, `create_labelingFile()`, `create_nonNA_bbox()`, `extract_rgbValues()`, `merge_values()`, `pivot_Labels()`, `heatmap_Labels()`, `plot_signal()`, `shiny_labels()`, `shiny_visualisation()` | not in 1.0: the crowns, labels and phenological signals will be in a separate package; until then, use the version before 1.0 (`legacy-v0`) |

## Main changes

* **Long series**: `generate_mosaics()` processes a series in chunks of dates (Time-SIFT), with a plan
  (`plan_mosaics()`: chunks, editable in R or as a CSV file; flight folders given by their full path; editable
  epoch, e.g. one mosaic for a flight on two days), a journal, the resumption of an interrupted chunk, a check of
  the free disk and a progressive cleaning of the projects.
* **OpenDroneMap** is the default engine (free; Windows, Linux, docker), installed by `canobs_install_odm()`;
  its use of the GPU is checked by `canobs_check_odm_gpu()`.
* **Co-registration**: `align_mosaics()` on a reference (lidar model, orthophoto...), with a journal of the quality
  of each measure, the tie points, a map of the shifts (JPEG) and the provenance in the metadata of each file. The
  inputs are never modified.
* **Provenance**: versions (canobsR and its commit, OpenDroneMap or Metashape, AROSICS, GDAL) and settings in the
  journals and in the metadata of the GeoTIFF files (`terra::describe(file)`).
* **Known issues**: an article lists the problems met and their solutions:
  <https://umr-amap.github.io/canobsR/articles/Known-issues.html>.
