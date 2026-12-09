# Install OpenDroneMap

Installs [OpenDroneMap](https://opendronemap.org) (ODM), the default
photogrammetry engine of canobsR, records it in the configuration of
canobsR and checks that it starts.

- **Windows**: downloads the installer of ODM and installs it without
  administrator rights (a few minutes), then checks whether ODM can use
  the NVIDIA GPU (see
  [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)).

- **Linux** (Ubuntu 20.04, 21.04 or 24.04, as ODM supports): downloads
  the source of ODM and compiles it with its script `configure.sh`,
  which installs system libraries with `sudo` (administrator password)
  and takes **1 to 2 hours**. From R in a terminal, the password is
  asked; in RStudio, where it cannot be, the function prints the command
  to run in a terminal; run `canobs_install_odm()` again afterwards to
  record ODM. The dense matching uses the NVIDIA GPU only if the CUDA
  toolkit was installed before (`/usr/local/cuda`); otherwise ODM
  computes on the processor (3-4 times slower for this step). Other
  distributions: use docker
  (`generate_mosaics(..., odm_runner = "docker")`).

- **macOS**: ODM runs with docker; this function only says so.

## Usage

``` r
canobs_install_odm(dir = NULL, version = .odm_tested, reinstall = FALSE)
```

## Arguments

- dir:

  character. Installation folder (no spaces or accents). Default
  `C:/ODM` on Windows (the folder of the installer), `~/ODM` on Linux.

- version:

  character. Version of ODM. Default: the version used to test and set
  the defaults of canobsR. `"latest"` for the latest release.

- reinstall:

  logical. Installs even if ODM is already in `dir`.

## Value

Invisibly, the path of `run.bat` (Windows) or `run.sh` (Linux), NULL if
ODM is not installed yet.

## Examples

``` r
if (FALSE) { # \dontrun{
canobsR::canobs_install_odm()
} # }
```
