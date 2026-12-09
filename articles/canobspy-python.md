# canobspy: the Python package

canobspy is the Python core of canobsR: Time-SIFT with ODM and
Metashape, co-registration and aggregation, reading of the flights,
resources of the computer. canobsR calls it in a separate process
(`python -m canobspy call ...`). It can be used alone, from Python or
from a terminal, for those who prefer Python or want to include it in
their own chain.

## Modules

| Module | Content |
|----|----|
| `canobspy.flights` | `list_flights()`, `parse_folder()`: flight folders, dates, drones, images; `data_report()` |
| `canobspy.timesift_odm` | `timesift_odm_process()`: Time-SIFT with ODM for a set of flights (one chunk); `flights_report()`: check of the images |
| `canobspy.timesift_metashape` | `Time_SIFT_process()`: Time-SIFT with Metashape (one chunk) |
| `canobspy.align` | `align_series()`: co-registration of a series of mosaics (AROSICS) |
| `canobspy.aggregate` | `aggregate_series()`, `aggregate_mosaic()`, `list_indices()`: coarser mosaics and indices |
| `canobspy.compare` | `coreg_pair()`: shifts between two mosaics (quality checks) |
| `canobspy.resources` | processors, memory, GPU, disk, power; `machine_report()` |
| `canobspy.monitor` | `Monitor`: use of the computer every 5 s; `summarize()` |

## Install

**With R**:
[`canobsR::canobs_setup()`](https://umr-amap.github.io/canobsR/reference/canobs_setup.md)
has already made the conda environment `canobs`, and canobspy is in the
folder `python` of the installed R package. From a terminal:

    conda activate canobs
    # folder of canobspy, given by:  R -e "cat(system.file('python', package = 'canobsR'))"
    # Windows:
    set PYTHONPATH=C:/Users/me/AppData/Local/R/win-library/4.5/canobsR/python
    # Linux, macOS:
    export PYTHONPATH=~/R/x86_64-pc-linux-gnu-library/4.5/canobsR/python
    python -m canobspy info

**Without R**, from the repository (folder `inst/python`):

    git clone https://github.com/umr-amap/canobsR
    cd canobsR/inst/python
    # Python 3.12, numpy, pillow, GDAL, AROSICS (conda-forge)
    conda env create -f environment.yml
    conda activate canobs
    pip install --no-deps .
    python -m canobspy selftest

ODM is installed apart (installer on Windows, docker or apptainer
elsewhere); Metashape through its Python module
(`pip install Metashape-2.3.2-...whl`) and a licence.

## Command line

    # versions of Python, canobspy, numpy, GDAL, AROSICS, Metashape
    python -m canobspy info
    # AROSICS finds a known shift between two synthetic images
    python -m canobspy selftest
    # activates a Metashape licence
    python -m canobspy metashape-activate KEY
    # calls canobspy.MODULE.FUNCTION(**args): what canobsR uses
    python -m canobspy call MODULE FUNCTION args.json result.json

    # Time-SIFT with ODM on some flights (unknown options are passed to ODM)
    python -m canobspy.timesift_odm --pathDIR D:/site/1_flights ^
        --out_dir_ortho D:/site/2_mosaics/orthomosaics ^
        --out_dir_project D:/site/2_mosaics/projects/chunk_001 ^
        --odm_path C:/ODM/run.bat

## From Python

``` python
from canobspy.flights import list_flights
from canobspy.timesift_odm import timesift_odm_process
from canobspy.align import align_series
from canobspy.aggregate import aggregate_series

flights = [f["folder"] for f in list_flights("D:/site/1_flights") if f["epoch"]]

# one chunk of dates (here the 10 first): one orthomosaic per date
timesift_odm_process(
    pathDIR="D:/site/1_flights",
    out_dir_ortho="D:/site/2_mosaics/orthomosaics",
    folder_names=flights[:10],
    odm_path="C:/ODM/run.bat",
    out_dir_project="D:/site/2_mosaics/projects/chunk_001",
    tmp_dir="D:/site/tmp",
    resol_ref=0.05,
    n_cores="auto",
    monitor_file="D:/site/2_mosaics/resources.csv")

# co-registration of all the mosaics, then 50 cm mosaics with indices
align_series("D:/site/2_mosaics/orthomosaics", "D:/site/2_mosaics/aligned",
             mode="previous")
aggregate_series("D:/site/2_mosaics/aligned", "D:/site/2_mosaics/mosaics_50cm",
                 resolution=0.5, indices=["GCC", "VARI"])
```

## What R adds

Some parts of the chain are in R today, and are not in canobspy:

- the plan of the chunks
  ([`plan_mosaics()`](https://umr-amap.github.io/canobsR/reference/plan_mosaics.md)),
  the journal and the resumption of a series, the copy of the images to
  a local disk (`stage_dir`), the checks of disk space;
- [`suggest_settings()`](https://umr-amap.github.io/canobsR/reference/suggest_settings.md)
  (the measures of the computer and of the data are in canobspy:
  `resources.machine_report()`, `flights.data_report()`);
- the final format of the ODM mosaics (white background, grid of
  Metashape) and the summaries printed after each chunk.

In Python, a long series is processed by calling
`timesift_odm_process()` once per chunk, with the folders of that chunk
(`folder_names`).
