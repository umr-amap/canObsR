# Known issues

The problems met when canobsR was tested on laptops, desktop computers
and servers, and what to do about them. Each entry gives what you see,
the cause, and the solution. **Detected:** says what canobsR now checks
by itself.

Start with:

``` r

canobsR::canobs_sitrep()
```

It checks the installation (Python environment, ODM, GPU, licences) and
names most of the problems below. The problems of the installation
itself (download, proxy, certificates, conda) are in the [installation
guide](https://umr-amap.github.io/canobsR/articles/Installation-guide.html#troubleshooting).

## Python environment

### `CondaSSLError` during `canobs_setup()`

**Cause.** The network refuses or intercepts the connections to
`conda.anaconda.org` (proxy, filtering of the institution).
**Detected.**
[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
tries again with the system certificates, then with the mirror
`repo.prefix.dev`, which installed the environment on a Linux laptop
where conda-forge gave these errors. If every source fails, see the
[installation
guide](https://umr-amap.github.io/canobsR/articles/Installation-guide.html#troubleshooting).

### The Python of the environment is an empty file, or the conda cache is damaged

**Cause.** Seen with the version before 1.0: `python.exe` of the
environment had become a file of 0 byte (a disk or conda cache problem),
and repairing it by hand needed an offline installation.

**Solution.** Rebuild the environment rather than repairing it:
`canobsR::canobs_setup(reinstall = TRUE)`.

**Detected.**
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
and every call to Python say when the Python of the environment is an
empty file, with this command.

### `proj.db` not found, or GDAL uses the files of another conda environment

**Cause.** Seen with the version before 1.0, where Python ran inside R
(reticulate): GDAL looked for its PROJ database in another conda
environment (`Cannot find proj.db`).

**Not possible any more.** Python runs in a separate process, which
receives the PROJ and GDAL folders of its own environment; the test of
[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
creates a coordinate system from its EPSG code.

### Python loads another copy of canobspy

**Cause.** Seen with the version before 1.0: modules loaded from two
places in the same session (a working folder and the installed package),
with different arguments
(`unused arguments (min_reliability = ..., suffix = ...)`).

**Not possible any more.** canobspy is read only from the installed
package; Python is started with `-P`, so that a folder named `canobspy`
in the working directory of R is not used. **Detected.**
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
prints the folder of the canobspy loaded, and a warning is given if it
is not the one of the package (e.g. a copy installed with `pip` in the
environment); the logs of
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
and
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
record it.

## After an update of canobsR

### `unused argument`, or a function behaves like the old version

**Cause.** The old version is still installed (`install_github()`
without `force = TRUE` may skip the installation), or it is still
loaded: R keeps the code it loaded when the session started.

**Solution.**

``` r

remotes::install_github("umr-amap/canobsR", force = TRUE)
# then restart R (RStudio: Session > Restart R)
```

**Detected.**
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
prints the commit installed (`canobsR 1.0.0, commit d2c7c98 ...`).
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
and
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
say when canobsR was reinstalled after the R session loaded it.

## ODM on Windows

### ODM stops at once with exit code `3221225477`, and its log is empty

`3221225477` is `0xC0000005`, an *access violation*: ODM’s own Python
crashes as it starts, before it writes anything. It also crashes outside
R, in a command prompt:

    cd /d C:\ODM
    call win32env.bat
    python -c "import numpy"
    echo %ERRORLEVEL%

(prints `-1073741819`, the same code).

**Cause 1 (seen on a laptop): another Python of the same version
installed on the computer.** ODM 3.x comes with its own Python 3.12. The
installer of Python from python.org writes a registry key
(`HKCU\Software\Python\PythonCore\3.12\PythonPath`) that every Python
3.12 reads, ODM’s included. ODM’s Python then loads files of the other
Python (here `_ctypes.pyd`), which do not match its own, and crashes.

**Solution.** In a command prompt (`cmd`), save the key, then delete it.
The other Python keeps working: it does not need this key. To undo,
double-click the saved `.reg` file.

    reg export "HKCU\Software\Python\PythonCore\3.12\PythonPath" "%USERPROFILE%\canobs_backup_PythonPath.reg" /y
    reg delete "HKCU\Software\Python\PythonCore\3.12\PythonPath" /f

If the key is under `HKLM` instead of `HKCU`, run the command prompt as
administrator. You can also uninstall the other Python if you do not use
it.

**Detected.**
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
and
[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
start ODM’s Python, list the folders of another Python in its search
path and the registry key that adds them, and print these two commands.
When ODM crashes during
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md),
the error names this cause.

**Cause 2: an old Microsoft Visual C++ runtime.** The ODM installer
updates it only when it is run with administrator rights. If the version
is older than 14.40, install the latest *Visual C++ Redistributable x64*
from
[Microsoft](https://learn.microsoft.com/cpp/windows/latest-supported-vc-redist)
(administrator rights). If its installer says that a newer version is
already installed, the runtime is not the cause.

**Detected.**
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
warns when the runtime is older than 14.40.

**Cause 3: an incomplete ODM.** For example, files quarantined by the
antivirus. Install ODM again with
[`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md),
and check the quarantine of the antivirus for files of `C:\ODM`.

### Other exit codes of ODM

| Code | Meaning | Usual cause |
|----|----|----|
| `3221225477` = `0xC0000005` | access violation | see above, when the log is empty; otherwise often memory |
| `3221226505` = `0xC0000409` | stack buffer overrun | often out of memory |
| `3221225781` = `0xC0000135` | a DLL was not found | incomplete ODM, antivirus |
| `3221225794` = `0xC0000142` | a DLL failed to initialise | same as above |

canobsR translates these codes in its error messages.

### ODM does not use the NVIDIA GPU

Run
[`canobs_check_odm_gpu()`](https://umr-amap.github.io/canobsR/reference/canobs_check_odm_gpu.md):
it checks the computer and reads the logs of the last run, and gives the
probable cause. ODM falls back to the processor silently in two cases,
both now reported by canobsR: it does not find the NVIDIA driver
(`No CUDA drivers detected`), or OpenMVS fails on the GPU
(`OpenMVS failed with GPU ... Falling back to CPU`), often for lack of
GPU memory on a laptop (then `downscale_factor_depth_map = 4`).

The ODM installer copies a dummy `nvcuda.dll` that hides the NVIDIA
driver.
[`canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
renames it. If it cannot (administrator rights),
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
says which file to rename. See [Is the GPU really
used?](https://umr-amap.github.io/canobsR/articles/Installation-guide.html#is-the-gpu-really-used)

### ODM in a folder with spaces or accents

ODM fails there.
[`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md)
refuses such a folder; the default is `C:/ODM`.

### `PYTHONHOME` or `PYTHONPATH` set in Windows

QGIS, ArcGIS or another Python sometimes set them for the whole
computer. canobsR removes them for its own Python and for ODM, and
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
notes when they are set. Other programs may still be disturbed by them.

## ODM on Linux

[`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md)
compiles ODM 3.6.2 in `~/ODM` (see the [installation
guide](https://umr-amap.github.io/canobsR/articles/Installation-guide.md)).

- **`Each download failed!` … `ceres-solver-2.0.0.tar.gz` … `404`**: the
  site of Ceres (a library compiled by ODM 3.6.2) no longer serves this
  archive. **Detected:**
  [`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md)
  takes the same version from the GitHub of Ceres. Run it again: the
  compilation resumes where it stopped.

- **`You are not on Ubuntu 21.04`**: the script of ODM compiles only on
  Ubuntu 20.04, 21.04 and 24.04 (not 22.04). It reads the version with
  `lsb_release -r`, which gives `22.3` on Linux Mint 22.3, although Mint
  22 is built on Ubuntu 24.04 with the same packages. **Detected:**
  [`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md)
  reads the Ubuntu version a system is built on (`UBUNTU_CODENAME` in
  `/etc/os-release`) and gives it to the script of ODM. Use docker on
  other distributions (Linux Mint 21 is built on Ubuntu 22.04, for
  example).

- **Nothing happens in RStudio**: ODM needs the administrator password,
  which RStudio cannot ask.
  [`canobs_install_odm()`](https://umr-amap.github.io/canobsR/reference/canobs_install_odm.md)
  prints the command to run in a terminal.

- **NVIDIA GPU not used**: ODM was compiled without the CUDA toolkit;
  the dense matching then runs on the processor (each date about 4 times
  slower).
  [`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
  says whether OpenMVS was compiled with CUDA. To use the GPU, on Ubuntu
  24.04 or a system built on it (Linux Mint 22), with the NVIDIA driver
  working (`nvidia-smi` answers; restart after an update of the driver),
  install CUDA 12.9, the version of the GPU image of ODM 3.6.2. Install
  only the toolkit (`cuda-toolkit-12-9`), not the package `cuda`, which
  would replace the driver:

      wget https://developer.download.nvidia.com/compute/cuda/repos/ubuntu2404/x86_64/cuda-keyring_1.1-1_all.deb
      sudo dpkg -i cuda-keyring_1.1-1_all.deb
      sudo apt-get update
      sudo apt-get install -y cuda-toolkit-12-9
      /usr/local/cuda/bin/nvcc --version

  Then compile ODM again, from R started in a terminal (the
  administrator password is asked):
  `canobsR::canobs_install_odm(reinstall = TRUE)`. It finds CUDA in
  `/usr/local/cuda` by itself.

- **ODM compiled elsewhere**: `canobs_setup(odm_path = ".../run.sh")`.
  canobsR also looks for it in `~/ODM`, `/opt/ODM` and `/code`. With
  docker (`odm_runner = "docker"`), canobsR runs the container with your
  user, so the files it writes are yours and not root’s. It also gives
  the GPU to the container when the image tag contains `gpu`, which
  needs the NVIDIA Container Toolkit.

## Processing

### The computer freezes during the alignment (SfM) of a chunk

**Cause.** The feature detection needs about 1.4 GB per thread. On a
laptop with 28 processors and 18 GB free, 11 threads fit; more saturated
the memory.

**Solution.** `n_cores = "auto"` (the default) now chooses the threads
within the free memory. Close the heavy programs (browser, other R
sessions) before a long run.

### A server is slower than a laptop

**Cause.** The cores of a server are often slower, and several steps of
ODM use few of them. The matching of the SfM even slows down with more
than 16 threads: 18.9 min with 50 threads and 2.8 min with 16, on a
server with 64.

**Solution.** canobsR caps the SfM at 16 threads. Set the Windows power
plan to *High performance*:
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md)
notes when a computer without battery uses *Balanced*. A server gains by
its memory, which lets it process several dates at the same time
(`parallel_epochs`), more than by its processors.

### `OpenMVS ran out of memory`, or the dense matching fails

**Detected.** The date is processed again automatically on the processor
with half of the threads: same result, slower.

**Solution, if it still fails:** `parallel_epochs = 1`, fewer threads
(`n_cores = 8`), or `downscale_factor_depth_map = 4`. The last option
uses depth maps at 1/4 of the image size instead of 1/2, so it needs
less memory but gives a less detailed surface. A smaller chunk
(`chunk_size`) does not reduce the memory per date: what counts is the
number of images of the date.

### ODM fails in `mvs_texturing` (exit code `3221226505` = `0xC0000409`, `Whoops! You ran out of memory!`)

**Cause.** The texturing of a large date (here 768 images, on a server
with 100 GB) ran out of memory while it blended the textures, after
hours of dense matching.

**Detected.** The date is resumed from the stage that failed, with half
of the threads (less memory). The depth maps and the point cloud are
kept. (Before this correction, canobsR took it for a failure of the
dense matching and computed the date again on the processor: about 4
hours lost.)

### `missing_parts` in the summary of a chunk: parts of the area not reconstructed

**Cause.** When the depth maps of a date do not fit in memory, ODM fuses
them by parts (sub-scenes), and skips a part that fails
(`Sub-scene ... could not be reconstructed, skipping`). The mosaic may
then have a hole, or a smeared zone, where that part was.

**What to do.** Look at these mosaics. More virtual memory (Windows page
file) lets ODM fuse the date at once.

**Detected.** canobsR counts the parts skipped per date, prints a
warning and adds the column `missing_parts` to the summary of the chunk.

### `ODM IS NOT USING THE NVIDIA GPU` for a large date, then fast depth maps

For the first minutes, OpenMVS chooses the neighbour views of each image
on the processor, and the GPU is idle. For dates of more than about 500
images, this lasted longer than the 3 minutes after which canobsR
warned. **Corrected**: the GPU is now judged only once the depth maps
are being written. A second case: a date resumed after the dense
matching (e.g. second try of the texturing), whose depth maps were
already there: the GPU had nothing to do. **Corrected**: the GPU is
judged only while new depth maps are written.

### `tiled = TRUE` in the summary of a chunk: dates fused by parts

**Cause.** The depth maps of a date did not fit in memory to be fused at
once, so ODM fused them by parts. The depth maps are the same, but it is
slower: about 1.5 h more per date of 500 images on a server. On Windows,
the limit is the RAM plus the page file.

**Solution.** A larger page file on a disk with space (Windows settings,
or ask the administrator).
[`suggest_settings()`](https://umr-amap.github.io/canobsR/reference/suggest_settings.md)
predicts which dates will be fused by parts.

### A chunk does not start: `needs ... GB, ... GB free`

**Cause.** During a chunk, the SfM block of all its dates takes about 45
MB per image until the end of the chunk. Each date being processed takes
about 0.35 GB per image with the default depth maps (measured on 20 Mpx
images), until its mosaic is made.

**Solution.** Free some space, or put `stage_dir` / `project_dir` on a
larger disk, or make smaller chunks.
[`suggest_settings()`](https://umr-amap.github.io/canobsR/reference/suggest_settings.md)
gives the disk needed per chunk.

**Detected.**
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
checks the disk before each chunk, and limits the dates processed at the
same time to the free disk.

### The disk fills up during a chunk (`No space left on device`, then ODM says `out of memory`)

**Cause.** Seen on a server, chunk of 10 dates (5115 images): the SfM
block kept until the end of the chunk the undistorted images of all the
dates (uncompressed TIFF, about 60 MB each), its features and matches,
and the project of a failed date stayed; the disk (1.4 TB free at the
start) filled up during the last date. ODM then crashes with
`Whoops! You ran out of memory!`, which is wrong here.

**Detected and avoided.** The SfM block is now emptied as the chunk
goes: its features and matches as soon as the SfM is done, the
undistorted images of each date as soon as its mosaic is made (also,
when a chunk is resumed, those of the dates done before); the project of
a failed date is deleted (it is made again from the block). Each date
checks the free disk before it starts. A full disk is reported as such,
without a second try.

### Very slow processing with flights or outputs on a network drive

**Cause.** ODM reads each image several times, and writes and reads its
project a lot.

**Solution.** Keep the flights and `out_dir` on the network drive, and
give a local `stage_dir`: the images of each chunk are copied there,
processed there, and deleted when its mosaics are made.

``` r

generate_mosaics(plan, stage_dir = "D:/canobs_stage", tmp_dir = "D:/canobs_stage/tmp")
```

**Detected.**
[`suggest_settings()`](https://umr-amap.github.io/canobsR/reference/suggest_settings.md)
proposes a `stage_dir`, and
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
warns when the flights, the projects or the temporary files are on a
network drive.

### Little free space on the system disk (Windows)

Windows, R and some programs write their temporary files on `C:`. With a
few GB free, they may fail in the middle of a run. **Detected.**
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
warns below 15 GB.

### `in N parts ... placed relative to each other by GPS` in the summary of a chunk

**Cause.** The SfM could not link all the images of the chunk into a
single block. ODM placed the parts relative to each other with the GPS
of the images, which is accurate to a few metres. This was seen on a
chunk of 10 dates (5115 images) flown with two drones.

**Consequence.** Dates, or zones, of different parts may be shifted
relative to each other.
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
corrects the shifts between dates.

### Two runs do not give exactly the same mosaic

For the same tree, the image used for the mosaic, and hence its colour
or its exact outline, may change between two runs with different
settings (threads, depth maps, chunks). This is expected. Compare runs
made with the same settings, and judge the series after
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md).

## Flights

### A folder is ignored, or the date is wrong

The date is read from the name of the folder, in the format `YYYYMMDD`
(for example `RGB_20250101`).
[`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md)
lists the folders it cannot read.

### The flight folders are organised by sector, mission, year…

[`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)
reads one folder of flight folders. When they are organised otherwise,
there is nothing to reorganise: make the plan by hand with the **full
path** of each flight folder (columns `chunk` and `path`, see
[`?plan_mosaics`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md),
section Plan made or edited by hand). Two flight folders can then have
the same name.

### A flight on two days, or a wrong date in a folder name

All the images of a folder make one mosaic, whatever their EXIF dates
([`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md)
reports the folders whose images were taken on several days). When one
mosaic is in two folders with different dates, or the date of a folder
name is wrong, edit the column `epoch` of the plan instead of renaming
the folders
([`?plan_mosaics`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)).
The images must be clean (one folder = the images of one mosaic, no
copies):
[`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md)
finds the copies, and
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md)
stops on them.

### Two drones, or two cameras, under one name

[`check_flights()`](https://umr-amap.github.io/canobsR/reference/check_flights.md)
reads the camera model in the EXIF of the images. It warns when a folder
contains another camera than the other folders with the same drone name,
which is usually a folder named wrongly. Flights of two drones on the
same date are planned separately with
`plan_mosaics(split_drones = TRUE)` (the default).

## Co-registration

### `TIFFAppendToStrip: Write error` during `align_mosaics()`

**Cause.** The system refused to write a file of `out_dir`: full disk,
no right to write there, or a file locked by another program (antivirus,
QGIS). Seen on a server after a chunk of 10 dates, at the very first
file.

**Detected.**
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
now checks the free space before it starts (about the size of the
mosaics to align), and turns a write error into a message with the free
space of the disk.

### `The given no-data value (nan) is out range for data type uint8` during `align_mosaics()`

**Cause.** The mosaics made with ODM by canobsR before 07/12/2026
declare a no-data value NaN on their 8-bit bands (written by terra).
AROSICS refuses it: every mosaic measured failed (seen on a server, with
a chunk of 10 dates). The grey references made from these mosaics also
took their white background for data.

**Solution.** Update canobsR, restart R, run
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
again: the failed mosaics are retried. Nothing to redo in the mosaics: a
NaN declared on integer bands is now ignored, the grey references are
made again (`_v2` files of `_references/`), and the new mosaics are
written without it.

### Every mosaic fails with a reference in another coordinate system

**Cause.** Seen with the version before 1.0: AROSICS needs the reference
and the mosaic in the same coordinate system, and the old chain changed
the coordinate system written in the files themselves, without
reprojecting.

**Not possible any more.**
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
reprojects the grey version of the reference (in `out_dir/_references/`)
into the system of the mosaics; the reference and the mosaics are only
read. A reference without coordinate system is refused with a message.
`out_dir` must be another folder than `mosaics_dir`.

### Mosaics missing after `align_mosaics()`

The mosaics that could not be aligned (`status` `failed` in
`align_journal.csv`) are not in `out_dir`.
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
ends with a warning listing them, and
[`aggregate_mosaics()`](https://umr-amap.github.io/canobsR/reference/aggregate_mosaics.md)
with a warning for the files it could not aggregate. Run the same
command again to retry them (other options:
[`?align_mosaics`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)).

### `MemoryError: Unable to allocate ... GiB` in `aggregate_mosaics()`

**Cause.** A mosaic of another site in the folder (e.g. a single mosaic
aligned into the folder of a series): the common grid of all the dates
is the union of their extents, here 20 x 110 km at 0.5 m.

**Corrected.**
[`aggregate_mosaics()`](https://umr-amap.github.io/canobsR/reference/aggregate_mosaics.md)
now stops before, and names the mosaics away from the others. Move them
to another folder (or `common_extent = FALSE`: each mosaic on its own
grid). Keep one folder per site and series.

### Hundreds of `Value 255 in the source dataset has been changed to 254` during `align_mosaics()`

**Cause.** Warnings of GDAL, printed by AROSICS and each of its
processes: the white pixels (255) of the mosaic are set to 254 so that
255 stays the no-data background. No effect on the alignment.

**Corrected.** These warnings now go to
`out_dir/logs/gdal_warnings.log`; one line at the end of
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
gives their number.

### `BrokenProcessPool` during `align_mosaics()`

**Cause.** A process of AROSICS ran out of memory and was stopped by the
system.

**Detected.**
[`align_mosaics()`](https://umr-amap.github.io/canobsR/reference/align_mosaics.md)
retries automatically with 4 times fewer processes, then with one.

## Metashape

- **No activated licence:** `generate_mosaics(engine = "metashape")`
  stops before starting, and
  [`library(canobsR)`](https://umr-amap.github.io/canobsR/) reminds it.
  See
  [Metashape](https://umr-amap.github.io/canobsR/articles/Installation-guide.html#metashape-optional).
- **Module before 2.3 on Windows:** it does not support the Python 3.12
  of canobsR. Use 2.3 or later. A 2.x licence works with every 2.x
  module.

## Something else

Open an issue on <https://github.com/umr-amap/canobsR/issues> with the
output of
[`canobs_sitrep()`](https://umr-amap.github.io/canobsR/reference/canobs_sitrep.md),
the error, and the log it names: `out_dir/logs/<chunk>.log` for
[`generate_mosaics()`](https://umr-amap.github.io/canobsR/reference/generate_mosaics.md).
