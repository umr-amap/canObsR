# Install, or check, everything canobsR needs outside R

Run it once after installing canobsR, and again after installing or
updating ODM by hand. An update of canobsR needs nothing more: canobspy,
its Python part, is run from the installed package. It can be run again
at any time: what is already installed is only checked.

Steps, each reported as `[OK]`, `[--]` (optional component absent) or
`[!!]` (problem, with what to do):

1.  **conda**: the one given in `conda`, else one already installed
    (Anaconda, Miniconda, Miniforge), else Miniforge is downloaded and
    installed in a folder of the user (no administrator rights needed);

2.  **Python environment** `envname` with Python, GDAL and AROSICS from
    conda-forge only (5 to 20 min the first time; an existing
    environment of another name is never modified);

3.  **canobspy**, the Python part of canobsR, shipped with the R package
    (same version);

4.  **checks**: imports and versions, and AROSICS co-registers two
    synthetic images with a known shift;

5.  **photogrammetry engines** (optional): ODM (and whether it can use
    an NVIDIA GPU), Metashape;

6.  the configuration is saved: the next R sessions use it
    automatically.

The full output, including conda's, is written to a log file (path
printed at the start and in
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)):
send it with any installation problem.

## Usage

``` r
canobs_setup(
  envname = "canobs",
  conda = "auto",
  conda_dir = NULL,
  odm_path = NULL,
  metashape_wheel = NULL,
  reinstall = FALSE,
  ask = interactive(),
  ssl_verify = "auto",
  mirror = TRUE
)
```

## Arguments

- envname:

  character. Name of the conda environment of canobsR.

- conda:

  character. `"auto"`: the conda used before, else one found on this
  computer, else Miniforge is installed. `"miniforge"`: always use a
  Miniforge installed for canobsR (in `conda_dir`), whatever else is
  installed: the most predictable choice if the existing conda is old or
  misconfigured. Or the path of a conda executable
  (`.../Scripts/conda.exe` on Windows, `.../bin/conda` elsewhere).

- conda_dir:

  character. Where to install Miniforge. Default: in the user folder
  (`%LOCALAPPDATA%/canobs/miniforge3` on Windows,
  `~/.local/share/canobs/miniforge3` elsewhere), or
  `C:/canobs-miniforge3` if the Windows user folder contains spaces or
  accents.

- odm_path:

  character. Path of ODM (`run.bat` of the Windows installer of ODM,
  `run.sh` of a native Linux installation). Default: option
  `canobsR.odm_path`, environment variable `ODM_PATH`, `C:/ODM/run.bat`.
  ODM is only needed by
  [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
  with `engine = "odm"`.

- metashape_wheel:

  character. Path of a Metashape Python module (`.whl`) to install in
  the environment (see
  [`canobs_install_metashape()`](https://umr-amap.github.io/canobsR/reference/canobs_install_metashape.md),
  which downloads it). Only needed by
  `generate_mosaics(engine = "metashape")`.

- reinstall:

  logical. Removes and recreates the Python environment.

- ask:

  logical. Asks before installing Miniforge (default: in interactive
  sessions).

- ssl_verify:

  character. Certificates used by conda for HTTPS. `"auto"` (default):
  the certificate store of the operating system (conda \>= 23.9, option
  `truststore`), which also contains the certificates that the IT of an
  institution installs when its network inspects HTTPS (the cause of
  "CondaSSLError ... certificate verification" on such networks), then
  the certificates of conda. Or the path of a CA certificate file
  (`.pem` or `.crt`, e.g. given by the IT): it is added to the
  certificates of conda.

- mirror:

  logical. If conda-forge cannot be downloaded from `conda.anaconda.org`
  (some institutional networks block the domains of Anaconda), try the
  mirror of conda-forge at `repo.prefix.dev` (same packages).

## Value

Invisibly, the configuration (see
[`canobs_config()`](https://umr-amap.github.io/canobsR/reference/canobs_config.md)).

## Examples

``` r
if (FALSE) { # \dontrun{
canobsR::canobs_setup()                                  # first installation, or check
canobsR::canobs_setup(odm_path = "D:/ODM/run.bat")        # ODM installed elsewhere than C:/ODM
canobsR::canobs_setup(conda = "miniforge")               # ignore the conda already installed
canobsR::canobs_sitrep()                                 # diagnosis, to send with a bug report
} # }
```
