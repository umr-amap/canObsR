# Install the Python module of Agisoft Metashape

Only needed by `generate_mosaics(engine = "metashape")`. Downloads the
Python module of Metashape (a `.whl` file of
<https://www.agisoft.com/downloads/installer/>), installs it in the
Python environment of canobsR and checks that a licence is activated.
The module needs a **Metashape Professional 2.x licence activated on the
computer** (in the Metashape application: *Help \> Activate product*); a
2.x licence works with every 2.x version, so the module can be more
recent than the installed application.

Modules before 2.3 do not support the Python 3.12 of canobsR on Windows.

## Usage

``` r
canobs_install_metashape(version = .metashape_tested, wheel = NULL)
```

## Arguments

- version:

  character. Version of the module. Default: the version tested with
  canobsR.

- wheel:

  character. Instead of `version`: path or URL of a `.whl` file already
  downloaded.

## Value

Invisibly, the version of the installed module.

## Examples

``` r
if (FALSE) { # \dontrun{
canobsR::canobs_install_metashape()
canobsR::canobs_install_metashape(wheel = "D:/downloads/metashape-2.3.2-cp39.cp310.cp311.cp312.cp313-none-win_amd64.whl")
} # }
```
