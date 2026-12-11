# Package index

## Installation

- [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
  : Install, or check, everything canobsR needs outside R
- [`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
  : Diagnosis of the installation of canobsR
- [`canobs_config()`](https://umr-amap.github.io/canobsR/reference/canobs_config.md)
  : Configuration saved by canobs_setup()
- [`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md)
  : Install OpenDroneMap
- [`canobs_check_odm_gpu()`](https://umr-amap.github.io/canobsR/reference/canobs_check_odm_gpu.md)
  : Does ODM use the NVIDIA GPU, and if not, why?
- [`canobs_install_metashape()`](https://umr-amap.github.io/canobsR/reference/canobs_install_metashape.md)
  : Install the Python module of Agisoft Metashape
- [`canobs_activate_metashape()`](https://umr-amap.github.io/canobsR/reference/canobs_activate_metashape.md)
  : Activate the Metashape licence for canobsR
- [`canobs_uninstall()`](https://umr-amap.github.io/canobsR/reference/canobs_uninstall.md)
  : Uninstall what canobsR installed outside R

## Before processing

- [`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md)
  : Check the drone image folders before processing
- [`suggest_settings()`](https://umr-amap.github.io/canobsR/reference/suggest_settings.md)
  : Suggest the settings of generate_mosaics() for a computer and a
  series of flights
- [`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)
  : Plan the processing of a long series of flights in chunks of dates

## Orthomosaics (Time-SIFT)

- [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
  : Orthomosaics of a long series of drone flights
- [`check_odm_epochs()`](https://umr-amap.github.io/canobsR/reference/check_odm_epochs.md)
  : Check that the ODM projects of a Time-SIFT run do not mix dates

## Co-registration

- [`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
  : Co-register a series of orthomosaics

## Miscellaneous

Lighter mosaics and spectral indices; unit windows of tree crowns for
labelling.

- [`aggregate_mosaics()`](https://umr-amap.github.io/canobsR/reference/aggregate_mosaics.md)
  : Lighter mosaics: coarser resolution and spectral indices
- [`rgb_indices()`](https://umr-amap.github.io/canobsR/reference/rgb_indices.md)
  : RGB spectral indices available in aggregate_mosaics()
- [`extract_unit_windows()`](https://umr-amap.github.io/canobsR/reference/extract_unit_windows.md)
  : Unit windows: a time series of images of each tree crown
