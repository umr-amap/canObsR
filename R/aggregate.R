#' RGB spectral indices available in aggregate_mosaics()
#'
#' @description
#' GCC, RCC, BCC, ExG, ExR, ExGR, GLI, VARI, NGRDI, NDYI, MGRVI, RGBVI, TGI, CIVE, VEG, BI and SAT (see the section
#' Indices of [aggregate_mosaics()] for the formulas and references).
#'
#' @return A data.frame: `name`, `formula` (R, G, B: digital numbers of the bands; r, g, b: chromatic coordinates,
#'   e.g. g = G / (R + G + B)) and `reference`.
#' @export
#' @examples
#' \dontrun{
#' rgb_indices()
#' }
rgb_indices <- function() {
   x <- .canobs_call("aggregate", "list_indices", .echo = FALSE)
   data.frame(name = vapply(x, function(i) i$name, ""), formula = vapply(x, function(i) i$formula, ""),
              reference = vapply(x, function(i) i$reference, ""), stringsAsFactors = FALSE)
}

.aggregate_options <- list(common_extent = TRUE, min_coverage = 0.5, background = c(255, 0), overwrite = FALSE,
                           epochs = NULL, suffix = NULL)

#' Lighter mosaics: coarser resolution and spectral indices
#'
#' @description
#' Makes, for each orthomosaic of `mosaics_dir` (typically the aligned mosaics of [align_mosaics()]), a lighter
#' version at `resolution` (0.5 m by default), easy to handle in QGIS or R, with the bands R, G, B and, optionally,
#' RGB spectral indices (see [rgb_indices()] for the list and formulas).
#'
#' * Each value is the **mean of the pixels** of the mosaic in the cell: an index is computed on each pixel (e.g. at
#'   5 cm), then averaged, like the colour bands (mean of the index, not index of the mean colour).
#' * All the outputs are on **one grid**, aligned on multiples of the resolution and covering all the mosaics (option
#'   `common_extent`): the dates overlay exactly and can be stacked directly (`terra::rast(files)`).
#' * The background of the mosaics (pixels white or black in the 3 bands) is no data; cells covered by less than half
#'   of mosaic pixels are no data (NaN).
#' * Output: `out_dir/<mosaic name>_50cm.tif` (`_1m` for 1 m, etc.), float32, one band per variable, named (`R`,
#'   `G`, `B`, `GCC`, ...). Mosaics already done are skipped: the function can be run again after new dates.
#' * **Elevation models** (`dem = TRUE`): the elevation model of each mosaic (same file name; by default the folder
#'   `dem` written by [align_mosaics()] in its output, or by [generate_mosaics()] next to its mosaics) is aggregated
#'   too, on **the same grid** as the mosaics (mean elevation of the valid pixels of each cell):
#'   `out_dir/dem/<mosaic name>_50cm.tif`, one band `elevation`.
#' * The versions and settings used are written in the metadata of each output (`terra::describe(file)`).
#'
#' @section Indices:
#' Available indices (`rgb_indices()` gives the same table). R, G, B: values of the bands; r, g, b: chromatic
#' coordinates (r = R / (R + G + B), etc.).
#'
#' | Name | Formula | Reference |
#' |---|---|---|
#' | `GCC` | G / (R + G + B) | Richardson et al. 2007 |
#' | `RCC` | R / (R + G + B) | Richardson et al. 2007 |
#' | `BCC` | B / (R + G + B) | Richardson et al. 2007 |
#' | `ExG` | 2g - r - b (chromatic coordinates) | Woebbecke et al. 1995 |
#' | `ExR` | 1.4r - g (chromatic coordinates) | Meyer et al. 1998 |
#' | `ExGR` | ExG - ExR | Meyer & Neto 2008 |
#' | `GLI` | (2G - R - B) / (2G + R + B) | Louhaichi et al. 2001 |
#' | `VARI` | (G - R) / (G + R - B), bounded to [-1, 1] | Gitelson et al. 2002 |
#' | `NGRDI` | (G - R) / (G + R) | Tucker 1979 |
#' | `NDYI` | (G - B) / (G + B) | Sulik & Long 2016 |
#' | `MGRVI` | (G^2 - R^2) / (G^2 + R^2) | Bendig et al. 2015 |
#' | `RGBVI` | (G^2 - R B) / (G^2 + R B) | Bendig et al. 2015 |
#' | `TGI` | G - 0.39 R - 0.61 B | Hunt et al. 2013 |
#' | `CIVE` | 0.441 R - 0.811 G + 0.385 B + 18.787 | Kataoka et al. 2003 |
#' | `VEG` | G / (R^0.667 B^0.333) | Hague et al. 2006 |
#' | `BI` | sqrt((R^2 + G^2 + B^2) / 3) | brightness |
#' | `SAT` | (max - min) / max of R, G, B | saturation (HSV) |
#'
#' @param mosaics_dir character. Folder of the mosaics.
#' @param out_dir character. Output folder.
#' @param resolution numeric. Pixel size of the outputs, in metres.
#' @param indices character. Indices to add after R, G and B, e.g. `c("GCC", "VARI")` (names and formulas: section
#'   Indices below), `"all"` for all of them; NULL (default) for R, G, B only.
#' @param dem `FALSE` (default), `TRUE` or the folder of the elevation models. `TRUE`: the folder `dem` inside
#'   `mosaics_dir` (output of [align_mosaics()] with `dem = TRUE`), otherwise next to it (output of
#'   [generate_mosaics()] with `keep_dem = TRUE`).
#' @param ... Advanced options (an unknown name is an error): `common_extent` (TRUE), `min_coverage` (0.5: minimum
#'   fraction of a cell covered by mosaic pixels), `background` (c(255, 0): values of the background in the 3 bands),
#'   `overwrite` (FALSE), `epochs` (names of the mosaics to process), `suffix` (default "50cm" for 0.5 m).
#' @return Invisibly, a data.frame with one row per mosaic: `file`, `output`, `status` ("done", "exists",
#'   "failed"), `hectares`, `seconds`, and `dem` (with `dem`: "done", "exists", "no elevation model" or "failed").
#'   A warning lists the mosaics that failed.
#' @export
#' @examples
#' \dontrun{
#' aggregate_mosaics("D:/bouamir/3_aligned", "D:/bouamir/4_mosaics_50cm", indices = c("GCC", "RCC", "BCC", "VARI"))
#' s <- terra::rast(list.files("D:/bouamir/4_mosaics_50cm", full.names = TRUE))   # all dates, all bands
#' # with the elevation models aligned by align_mosaics(dem = TRUE)
#' aggregate_mosaics("D:/bouamir/3_aligned", "D:/bouamir/4_mosaics_50cm", dem = TRUE)
#' }
aggregate_mosaics <- function(mosaics_dir, out_dir, resolution = 0.5, indices = NULL, dem = FALSE, ...) {
   dots <- list(...)
   bad <- setdiff(names(dots), names(.aggregate_options))
   if (length(bad)) stop("Unknown option(s): ", paste(bad, collapse = ", "), ". Options: ",
                         paste(names(.aggregate_options), collapse = ", "), " (see ?aggregate_mosaics).", call. = FALSE)
   opt <- utils::modifyList(.aggregate_options, dots, keep.null = TRUE)
   if (!dir.exists(mosaics_dir)) stop("Folder not found: ", mosaics_dir, call. = FALSE)
   if (identical(indices, "all")) indices <- rgb_indices()$name
   dem_dir <- NULL
   if (!isFALSE(dem) && !is.null(dem)) {
      inside <- file.path(mosaics_dir, "dem"); beside <- file.path(dirname(normalizePath(mosaics_dir, winslash = "/")), "dem")
      dem_dir <- .dem_dir(dem, if (dir.exists(inside)) inside else beside,
                          "in or next to the mosaics (dem = TRUE of align_mosaics(), keep_dem = TRUE of generate_mosaics())")
   }
   dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
   rows <- .canobs_call("aggregate", "aggregate_series",
                        mosaics_dir = normalizePath(mosaics_dir, winslash = "/"),
                        out_dir = normalizePath(out_dir, winslash = "/"), resolution = resolution,
                        indices = as.list(indices), common_extent = opt$common_extent, min_coverage = opt$min_coverage,
                        background = as.list(opt$background), overwrite = opt$overwrite,
                        epochs = if (is.null(opt$epochs)) NULL else as.list(opt$epochs), suffix = opt$suffix,
                        dem_dir = dem_dir, provenance = .provenance())
   out <- do.call(rbind, lapply(rows, function(r) data.frame(file = r$file, output = r$output, status = r$status,
                                                             hectares = if (is.null(r$hectares)) NA_real_ else r$hectares,
                                                             seconds = r$seconds,
                                                             dem = if (is.null(r$dem)) NA_character_ else r$dem,
                                                             stringsAsFactors = FALSE)))
   if (is.null(dem_dir)) out$dem <- NULL
   bad <- out$status == "failed"
   if (any(bad)) warning(sum(bad), " mosaic(s) not aggregated: ", paste(basename(out$file[bad]), collapse = ", "),
                         " (see the messages above).", call. = FALSE)
   if (!is.null(dem_dir)) {
      bad <- grepl("^failed", out$dem)
      if (any(bad)) warning(sum(bad), " elevation model(s) not aggregated: ", paste(basename(out$file[bad]), collapse = ", "),
                            call. = FALSE)
   }
   invisible(out)
}
