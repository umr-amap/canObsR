# Installation

canobsR is installed in a few commands typed in R (RStudio or not): one
installs the R package,
[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
installs everything canobsR needs outside R, and
[`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md)
installs the photogrammetry engine. This page explains them, what they
print, and what to do if something goes wrong.

**Windows or Linux: what differs.** Everything is done in R, in RStudio,
the same way on both systems, and the functions of canobsR are the same.
Only two steps differ on Linux, because they install system software and
need the administrator password (`sudo`), which is typed in a
**terminal**, not in the R console:

|  | Windows | Linux (Ubuntu 24.04 / Linux Mint 22…) |
|----|----|----|
| R and RStudio | installers | packages of the distribution, or of CRAN |
| system libraries for the R packages sf and terra | none (compiled packages) | once, in a terminal: see 1. |
| [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md) (Python environment) | in R, no administrator rights | same |
| [`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md) (ODM) | in R: installer, a few minutes, no administrator rights | in R; ODM is compiled (1-2 h) and asks the administrator password in a terminal: in RStudio, it opens its **Terminal tab** by itself |
| NVIDIA GPU | driver only | driver and CUDA toolkit, before ODM: see [Known issues](https://umr-amap.github.io/canobsR/articles/Known-issues.html#odm-on-linux) |
| processing ([`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md) … [`aggregate_mosaics()`](https://umr-amap.github.io/canobsR/reference/aggregate_mosaics.md)) | in R | same |

RStudio has a terminal next to its console (tab *Terminal*, or *Tools \>
Terminal \> New Terminal*): no need to leave RStudio. Commands for the
terminal are shown here in blocks without R code (`sudo apt ...`); the
prompt of a terminal ends with `$`, that of R with `>`: R commands typed
in a terminal, or terminal commands typed in R, give errors.

## What is installed, and why

canobsR is a thin R package. The processing itself (Time-SIFT, colour
calibration, co-registration) is done by **canobspy**, a Python package
shipped inside canobsR, with two Python libraries that have no R
equivalent: **GDAL** (Python bindings) and **AROSICS** (co-registration
of images). Python runs in a dedicated **conda environment**, called
`canobs`, and always in a separate process: it never interferes with the
GDAL of the R packages `terra` and `sf`, nor with other Python
installations of your computer.

| Component | Needed for | Installed by |
|----|----|----|
| R package canobsR | everything | `remotes::install_github()` |
| conda (Miniforge if you have none) | the Python environment | [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md) |
| environment `canobs`: Python 3.12, GDAL, AROSICS, canobspy | everything | [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md) |
| [OpenDroneMap](https://opendronemap.org) (ODM) | `generate_mosaics(engine = "odm")`, the default | [`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md) (Windows: installer, a few minutes; Linux: compiled, 1-2 h); an ODM already installed is detected by [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md) |
| Agisoft Metashape Professional (2.x licence) | `generate_mosaics(engine = "metashape")` | you (application), [`canobs_install_metashape()`](https://umr-amap.github.io/canobsR/reference/canobs_install_metashape.md) (Python module), optional |
| NVIDIA GPU | ODM 3 to 4 times faster | optional |

Disk space: about 3 GB for the conda environment (plus ~0.5 GB for
Miniforge if it is installed), 6 GB for ODM.

## 1. Install R (and RStudio)

R 4.0 or later ([CRAN](https://cran.r-project.org/)); RStudio is
recommended but not required. Rtools is **not** needed on Windows:
canobsR contains no code to compile.

**Linux**: R packages are compiled on the computer, and some (sf, terra,
used by canobsR) need system libraries. Once, in a terminal (Ubuntu,
Linux Mint; the administrator password is asked):

    sudo apt-get install -y r-base r-base-dev build-essential libcurl4-openssl-dev libssl-dev libxml2-dev \
       libfontconfig1-dev libgdal-dev libgeos-dev libproj-dev libudunits2-dev libsqlite3-dev

(`r-base r-base-dev` can be left out if R is already installed.) To
install the R packages faster (compiled by Posit for Ubuntu instead of
compiled on the computer), before step 2, in R:

``` r

options(repos = c(CRAN = "https://packagemanager.posit.co/cran/__linux__/noble/latest"))   # Ubuntu 24.04, Mint 22
```

## 2. Install the R package

``` r

install.packages("remotes")
remotes::install_github("umr-amap/canobsR")
```

## 3. Install the Python environment: `canobs_setup()`

In a **new R session** (RStudio: *Session \> Restart R*):

``` r

canobsR::canobs_setup()
```

The first run takes **5 to 15 minutes**, mostly to download the Python
packages (~0.5 GB, once). They are installed from a list of exact
versions tested for each system (Windows, macOS Intel and Apple Silicon,
Linux): conda has nothing to resolve, and everybody gets the same
environment. It goes through six steps, and reports each check as
`[OK]`, `[--]` (optional component not found) or `[!!]` (problem,
followed by what to do), and ends with a summary of what is still to do:

        canobsR 1.0.0 - installation of the Python environment
        log: C:/Users/me/AppData/Roaming/R/config/R/canobsR/setup_20261125_101500.log

    ==> 1/6 conda
    [--] no conda found on this computer
    Install Miniforge (conda of conda-forge, ~400 MB on disk) in C:/Users/me/AppData/Local/canobs/miniforge3? (Yes/no/cancel)
    [OK] conda 25.9.1: C:/Users/me/AppData/Local/canobs/miniforge3/Scripts/conda.exe

    ==> 2/6 Python environment 'canobs' (Python, GDAL, AROSICS; conda-forge packages only)
         creation from the list of packages tested for win-64 (python 3.12.16, gdal 3.13.3, arosics 1.14.0, numpy 2.5.5; 173 packages)
         download and installation: 3 to 15 min depending on the connection (~0.5 GB, once)...
          Downloading and Extracting Packages: ...working... done
          Preparing transaction: ...working... done
          Verifying transaction: ...working... done
          Executing transaction: ...working... done
    [OK] environment created

    ==> 3/6 canobspy (Python part of canobsR)
    [OK] used directly from the R package (always the same version as canobsR): C:/Users/me/AppData/Local/R/win-library/4.5/canobsR/python

    ==> 4/6 checks
    [OK] python 3.12.16
    [OK] canobspy 1.0.0
    [OK] numpy 2.5.5
    [OK] gdal 3.13.3
    [OK] arosics 1.14.0
         AROSICS test: co-registration of two synthetic images with a known shift...
    [OK] AROSICS: image shifted by (3, -2) px, correction found (-3, 2) px, 16 local tie points, 0.9 s

    ==> 5/6 photogrammetry engines (optional)
    ODM (default photogrammetry engine of canobsR) is not installed. Install ODM 3.6.2 in C:/ODM now (download of 245 MB, 5-10 min)? (Yes/no/cancel) yes
         download of https://github.com/OpenDroneMap/ODM/releases/download/v3.6.2/ODM_Setup_3.6.2.exe (245 MB)...
         installation of ODM 3.6.2 in C:/ODM (5-10 min). ...
    [OK] ODM installed in C:/ODM
    [OK] ODM 3.6.2: C:/ODM/run.bat
    [OK] NVIDIA GPU: ODM's dummy nvcuda.dll renamed, dense matching will use the GPU
    [--] Metashape module not installed: only needed by generate_mosaics(engine = "metashape") (canobsR::canobs_install_metashape())

    ==> 6/6 configuration
    [OK] saved in C:/Users/me/AppData/Roaming/R/config/R/canobsR/config.rds

    ----------------------------------------------------------------------------------------------------
     canobsR: Python environment ready in 16.2 min.
     Still to do:
       1. optional, only for engine = "metashape":   canobsR::canobs_install_metashape()
     Diagnosis at any time: canobsR::canobs_sitrep()     Log: C:/Users/me/AppData/Roaming/R/config/R/canobsR/setup_...log
    ----------------------------------------------------------------------------------------------------

What
[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
does, and does not do:

- **conda**: it uses the conda already installed on the computer
  (Anaconda, Miniconda, Miniforge), or installs
  [Miniforge](https://conda-forge.org/download/) in your user folder
  after asking. `canobs_setup(conda = "miniforge")` always uses a
  Miniforge of its own, whatever else is installed: the safest choice
  when the existing conda is old or behaves strangely.
- **environment**: packages come from **conda-forge only**. An existing
  environment of another name is never modified; `canobs` is created
  once, then only checked.
- **configuration**: saved in your user folder; the next R sessions find
  the environment, ODM, etc. automatically. Nothing is added to your
  `PATH`, nothing is written in `.Rprofile`.
- It can be run again at any time: what is installed is only checked.
  Run it again after installing or updating ODM by hand (it detects it
  and checks its GPU); canobspy needs nothing: it is always the copy of
  the installed canobsR.

## 4. Install OpenDroneMap (default photogrammetry engine)

ODM is needed to make mosaics;
[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
does not install it by itself (on Windows, in an interactive session, it
only offers to). Install it with:

``` r

canobsR::canobs_install_odm()
```

If ODM is already installed, it says so and records it.

- **Windows**: it downloads the installer of the version of ODM used to
  test canobsR (3.6.2, 245 MB), installs it in `C:/ODM` without
  administrator rights (Windows may ask permission to install the
  Microsoft Visual C++ libraries: accept), records it in the
  configuration and checks the GPU. To install it by hand:
  `ODM_Setup_x.y.z.exe` from
  <https://github.com/OpenDroneMap/ODM/releases>, then
  [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
  again (or `canobs_setup(odm_path = "D:/ODM/run.bat")` if it is not in
  `C:/ODM`).

- **Linux** (Ubuntu 24.04, 21.04 or 20.04, the versions ODM supports, or
  a system built on them: Linux Mint 22 or 20, Pop!\_OS…): ODM is
  compiled on the computer, in `~/ODM`:

  ``` r

  canobsR::canobs_install_odm()
  ```

  It downloads the source of ODM 3.6.2 and runs its script
  `configure.sh`, which installs system libraries with `sudo` (your
  administrator password) and compiles ODM: **1 to 2 hours** (about 20
  min on a recent laptop), about 15 GB. In **RStudio**, the compilation
  starts in its *Terminal* tab, where the password is asked (nothing is
  shown while typing); R stays free meanwhile. When the Terminal shows
  `=== finished`, run
  [`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md)
  again: it checks and records ODM. From R started in a terminal (`R`),
  everything happens in that terminal. The dense matching uses the
  NVIDIA GPU only if the CUDA toolkit was installed **before** (see
  [Known
  issues](https://umr-amap.github.io/canobsR/articles/Known-issues.html#odm-on-linux));
  otherwise it runs on the processor, about 4 times slower per date. ODM
  already compiled elsewhere: `canobs_setup(odm_path = ".../run.sh")`.
  Other distributions, and macOS: ODM runs with
  [docker](https://docs.docker.com/get-docker/)
  (`generate_mosaics(..., odm_runner = "docker")`).

**NVIDIA GPU (Windows)**: the Windows installer of ODM contains a dummy
`nvcuda.dll` that hides the NVIDIA driver, so ODM silently computes on
the processor (3 to 4 times slower).
[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
and
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
detect it and rename it `nvcuda.dll.odm_dummy`; if they cannot (no write
access to the ODM folder), they print a warning that cannot be missed:
rename it yourself, once, as administrator. Without an NVIDIA GPU,
nothing to do.

### Is the GPU really used?

[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
checks that nothing hides the NVIDIA driver, but only a real computation
shows whether ODM uses the GPU. During
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md),
canobsR watches the GPU while the depth maps are computed, and prints a
warning that cannot be missed if it stays idle
(`ODM IS NOT USING THE NVIDIA GPU`) or if OpenMVS fails on the GPU and
ODM goes on on the processor (`OpenMVS FAILED ON THE GPU`; ODM itself
does it silently). The processing goes on, on the processor (3 to 10
times slower). To know why, at any time, even during the run:

``` r

canobsR::canobs_check_odm_gpu()
```

In a few seconds, without running ODM, it checks the computer (NVIDIA
driver, start of CUDA as ODM checks it, ODM’s dummy `nvcuda.dll`, power
settings) and reads the logs of the last
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
(or of the `out_dir` given), date by date: GPU used, idle, or failed. It
ends with the probable cause and what to do. `test = TRUE` also runs
OpenMVS for a few minutes on a scene of the project, with all its
messages: this needs a project that still exists,
i.e. [`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
paused during the depth maps of a date, or run with
`keep_projects = TRUE` (canobsR empties the project of each date once
its mosaic is made).

Frequent causes, seen on our computers:

- **laptop with the Windows energy saver on, or on battery**: the NVIDIA
  GPU is left unused or limited to a few watts. Seen on a laptop (RTX
  2000 Ada): GPU idle in energy saver mode, used at 89 % in *Best
  performance*. canobsR warns at the start of each ODM run (and
  [`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md))
  when the computer is on battery or the energy saver is on. Plug it in,
  turn the energy saver off, choose *Settings \> System \> Power \> Best
  performance*, and the performance profile of the maker’s software if
  there is one;
- **ODM’s dummy `nvcuda.dll`** (Windows installer of ODM): renamed by
  [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
  /
  [`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md);
- **not enough GPU memory** for the depth maps (laptop GPUs of 4-8 GB):
  ODM then fails, and canobsR processes the date again on the processor
  automatically; `downscale_factor_depth_map = 4` needs 4 times less
  memory.

The Windows Task Manager does not show CUDA computations when
“hardware-accelerated GPU scheduling” is on: use `nvidia-smi` in a
terminal (memory used and `GPU-Util`), or
[`canobs_check_odm_gpu()`](https://umr-amap.github.io/canobsR/reference/canobs_check_odm_gpu.md).

## 5. Metashape (optional)

To use `generate_mosaics(engine = "metashape")`, you need Metashape
Professional with a **2.x licence activated on the computer** (in the
application: *Help \> Activate product*), and its Python module in the
environment of canobsR:

``` r

canobsR::canobs_install_metashape()
```

It downloads the Python module of Metashape (2.3.2 by default, ~150 MB),
installs it and checks that the licence is activated. A 2.x licence
works with every 2.x version: the module can be more recent than the
application. If no licence is activated, it says so in a frame that
cannot be missed,
[`library(canobsR)`](https://umr-amap.github.io/canobsR/) reminds it,
and `generate_mosaics(engine = "metashape")` stops before starting. To
activate it:

``` r

canobsR::canobs_activate_metashape("XXXXX-XXXXX-XXXXX-XXXXX-XXXXX")     # licence key (node-locked)
canobsR::canobs_activate_metashape(server = "27000@licences.my-lab.fr")  # or licence server (floating)
```

The key is sent to Agisoft (internet access to agisoft.com needed) and
not stored by canobsR; the activation is the same as in the application
(*Help \> Activate product*). Modules before 2.3 cannot be used on
Windows (they do not support the Python 3.12 of canobsR). Without
internet access to agisoft.com: download the *Python 3 Module* from
<https://www.agisoft.com/downloads/installer/>, then
`canobs_install_metashape(wheel = "<path of the .whl file>")`.

## 6. Check the installation

``` r

canobsR::canobs_sitrep()
```

prints what is installed and checks that it still works (it installs
nothing). **Copy its output, and the log file it names, in any bug
report** (<https://github.com/umr-amap/canobsR/issues>).

A first real test, on the **test data** of canobsR: 3 flights over the
same forest (133 images), on Zenodo ([download
canObsR_data.zip](https://zenodo.org/records/14748367/files/canObsR_data.zip?download=1&preview=1)).
Unzip it, then:

``` r

flights <- "C:/canobs_test/canObsR_data/1_my_drone_data"      # the folder that contains the flight folders
chk <- canobsR::check_flights(flights)                         # reads the EXIF of the images, changes nothing
chk$folders
s <- canobsR::suggest_settings(flights)                        # settings for this computer
plan <- canobsR::plan_mosaics(flights, "C:/canobs_test/results", settings = s)
canobsR::generate_mosaics(plan, settings = s)                  # 3 mosaics: 20 min to 2 h depending on the computer
```

With your own data: one subfolder per date, e.g. `RGB_20250101` (see the
[README](https://umr-amap.github.io/canobsR/index.md)).

## Troubleshooting

| Message | Cause, and what to do |
|----|----|
| `download of Miniforge failed` | No internet access, proxy or firewall. Behind a proxy, set it before: `Sys.setenv(https_proxy = "http://proxy:port", http_proxy = "http://proxy:port")`. Or install Miniforge by hand (<https://conda-forge.org/download/>, “Just Me”) and run `canobs_setup(conda = "<folder>/Scripts/conda.exe")`. |
| `conda could not create the environment` | Look at the last lines printed, the full output is in the log. Frequent causes: proxy (conda needs `https://conda.anaconda.org`), antivirus blocking files, disk full, old conda. Try `canobs_setup(conda = "miniforge")`. |
| `CondaSSLError ... certificate verification` | The network inspects HTTPS (firewall) or blocks the domains of Anaconda. [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md) tries by itself the certificates of the system and the conda-forge mirror `repo.prefix.dev`. |
| `the path of conda contains spaces or accents` | Some packages fail to install there (frequent with Windows user names). `canobs_setup(conda = "miniforge")` installs Miniforge in `C:/canobs-miniforge3` in that case. |
| `The Python environment of canobsR is not installed` | [`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md) has not been run on this computer, or the environment was deleted: run it. |
| `ODM WILL NOT USE THE GPU` | See *NVIDIA GPU* above. |
| ODM stops at once, exit code `3221225477`, empty log | ODM’s own Python crashes: see [Known issues](https://umr-amap.github.io/canobsR/articles/Known-issues.html#odm-stops-at-once-with-exit-code-3221225477-and-its-log-is-empty). [`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md) names the cause. |
| Anything else | `canobs_setup(reinstall = TRUE)` recreates the environment from scratch. Otherwise, open an issue with the output of [`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md) and the log. |

## Uninstall

``` r

canobsR::canobs_uninstall()   # environment, Miniforge and ODM if installed by canobsR, configuration (asks)
remove.packages("canobsR")    # then, in a new R session
```

A conda or an ODM that existed before canobsR is kept, as well as the
mosaics and projects.
