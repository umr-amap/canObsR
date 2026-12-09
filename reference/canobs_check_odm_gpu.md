# Does ODM use the NVIDIA GPU, and if not, why?

Says why ODM does or does not use the NVIDIA GPU for the dense matching
(depth maps, the step of ODM that uses it), in a few seconds and without
running ODM:

- the **computer**: NVIDIA driver (`nvidia-smi`), start of CUDA as ODM
  checks it, ODM's dummy `nvcuda.dll` (Windows), power settings
  (battery, energy saver, power limit of the GPU), memory of the GPU;

- the **logs of
  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)**
  (`out_dir/logs/`), date by date: GPU used, GPU idle, or OpenMVS failed
  on the GPU and ODM computed on the processor (ODM does so silently:
  `OpenMVS failed with GPU ... Falling back to CPU`), with the messages
  of OpenMVS about CUDA.

It ends with the probable cause and what to do.

With `test = TRUE`, it also runs the dense matching of OpenMVS for a few
minutes on a scene of an ODM project, while the GPU is watched, and
shows all the messages of OpenMVS. A scene exists only while a date is
being processed: canobsR empties the project of each date once its
mosaic is made. So pause
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
during the depth maps of a date (Escape, or close R), or run it with
`keep_projects = TRUE`, then run this test.

Frequent causes of an unused GPU: ODM's dummy `nvcuda.dll` (renamed by
[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md));
a laptop in power saving mode or on battery (Windows: Settings \> System
\> Power \> "Best performance", and the profile of the maker's
software); a GPU without enough memory for the depth maps (then
`downscale_factor_depth_map = 4`); a driver updated without restarting
the computer.

## Usage

``` r
canobs_check_odm_gpu(
  out_dir = canobs_config()$last_out_dir,
  test = FALSE,
  seconds = 240
)
```

## Arguments

- out_dir:

  character. `out_dir` of
  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md),
  whose logs are read. Default: the last
  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
  run on this computer. `NULL` when there was none: only the computer is
  checked.

- test:

  logical. Also runs OpenMVS on a scene of a project in `out_dir` (see
  Description).

- seconds:

  numeric. Maximum duration of the test.

## Value

Invisibly, a list: `cause`, `fix`, `checks` (status and text of each
check), `dates` (what the logs say per date), and `test` (results of the
test of OpenMVS, if run).

## Examples

``` r
if (FALSE) { # \dontrun{
canobs_check_odm_gpu()                                  # logs of the last generate_mosaics()
canobs_check_odm_gpu("D:/bouamir/2_mosaics")            # logs of another run
canobs_check_odm_gpu("D:/bouamir/2_mosaics", test = TRUE)
} # }
```
