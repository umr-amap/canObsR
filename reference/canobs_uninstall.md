# Uninstall what canobsR installed outside R

Removes, after asking for each one, what
[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
and its companions installed outside R:

- the Python environment of canobsR (`canobs`, with canobspy's
  dependencies and the Metashape module);

- Miniforge, only if it was installed by canobsR (in its own folder, see
  [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md));

- OpenDroneMap, only if it was installed by
  [`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md)
  (Windows: its own uninstaller);

- the configuration of canobsR (in the user folder; it also holds the
  logs of the installation).

Nothing else is touched: a conda or an ODM that existed before is kept,
as well as the mosaics and projects. The R package itself is removed
with `remove.packages("canobsR")`, after this function.

## Usage

``` r
canobs_uninstall(ask = interactive(), odm = TRUE)
```

## Arguments

- ask:

  logical. Asks before each removal (default in interactive sessions).
  With `FALSE`, everything listed above is removed.

- odm:

  logical. Also proposes to uninstall ODM (when installed by canobsR).

## Value

Invisibly, a named logical vector: what was removed.

## Examples

``` r
if (FALSE) { # \dontrun{
canobsR::canobs_uninstall()
remove.packages("canobsR")
} # }
```
