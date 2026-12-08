.align_options <- list(ref_resolution = 0.5, min_ref_coverage = 0.9, grid_res = 200L, window_size = 200L,
                       max_shift = 60L, max_iter = 100L, max_memory_gb = "auto", min_points = 10L, resampling = "cubic",
                       overwrite = FALSE, on_error = "continue", epochs = NULL,
                       plan = NULL, share_by_chunk = TRUE, max_candidates = 3L, window_pos = NULL,
                       min_reliability = NULL, vector_map = TRUE)

#' Co-register a series of orthomosaics
#'
#' @description
#' Aligns each orthomosaic of `mosaics_dir` on a reference with [AROSICS](https://github.com/GFZ/arosics), and writes
#' the aligned mosaics in `out_dir`, with the same file names. Mosaics are dated by the `YYYYMMDD` of their file name
#' (as made by [generate_mosaics()]).
#'
#' Two choices: **how** the mosaics are corrected (`method`) and **on what** (`mode`).
#'
#' `method`:
#' * `"local"` (default): shifts measured on a grid of tie points (every `grid_res` pixels), then the mosaic is warped
#'   so that each zone gets its own correction. Corrects deformations that vary across the site: tilt, a bowl shape,
#'   or parts of the area placed by GPS when the SfM of a chunk split. The mosaic is resampled. Needs texture over
#'   the whole site (at least `min_points` valid tie points).
#' * `"global"`: one X/Y shift for the whole mosaic, measured in a single matching window (`window_size` pixels of
#'   the reference, at `window_pos` or at the centre of the overlap). Only the position of the mosaic changes: it is
#'   not resampled and cannot be distorted. Enough when the mosaics are only offset (e.g. GPS of the drone); faster
#'   and more robust when the site has little texture, but leaves the deformations as they are.
#'
#' Run again with the other `method`, the mosaics are aligned again; to compare both, give two `out_dir`.
#'
#' **A reference is needed**: the drone mosaics are placed by the GPS of the drone (decimetres to metres), and are
#' aligned on a well georeferenced raster: a lidar model (surface model, canopy height model, intensity), an
#' orthophoto with ground control points... Three modes (`mode`):
#' * `"fixed"` (default): all the mosaics on **one reference raster** (`reference`): an RGB mosaic, or a single-band
#'   raster (e.g. a lidar model). The errors cannot accumulate along the series;
#' * `"previous"`: the first mosaic is aligned on `reference`, then each mosaic on the **last mosaic already
#'   aligned** before it in time that covers at least `min_ref_coverage` (90 %) of the largest mosaic (partial flights
#'   are not used as references): each date is compared with a recent one (similar vegetation and light). Without
#'   `reference`, the first mosaic is the anchor of the series and is not moved: the series is consistent, but placed
#'   by the GPS of its first date;
#' * `"nearest"`: `reference` is a **folder of dated rasters** (`YYYYMMDD` in the file names): each mosaic is aligned
#'   on the closest one in time, before or after (the one before if two are as close).
#'
#' The reference is first aggregated to `ref_resolution` (0.5 m): the result is practically the same as at 5 cm, many
#' times faster. An RGB reference (or mosaic) is converted to grey (mean of the RGB bands; white background = no
#' data); a single-band reference, such as a lidar model, keeps its values (band 1, only aggregated). AROSICS
#' matches the grey level of the mosaic with this band: with a lidar surface model, the shapes of the crowns.
#'
#' Like [generate_mosaics()], it can be stopped and run again: `out_dir/align_journal.csv` records each mosaic as soon
#' as it is aligned (reference, number of tie points, median shift), and the failed mosaics are retried. The tie
#' points of each mosaic measured are saved in `out_dir/tie_points/` (CSV, and with the local method a JPEG map of
#' the shifts, `<mosaic>_vector_map.jpeg`) and the 0.5 m references in `out_dir/_references/`.
#'
#' The mosaics of `mosaics_dir` and the reference are only read, never modified: `out_dir` must be another folder
#' (not `mosaics_dir`, nor a folder inside it). A reference in another coordinate system than the mosaics (e.g. a
#' lidar model in another EPSG) is reprojected: its grey version, in `out_dir/_references/`, is made in the
#' coordinate system of the mosaics.
#'
#' **Elevation models** (`dem = TRUE`): the elevation models made with the mosaics (`keep_dem = TRUE` of
#' [generate_mosaics()], folder `dem/` next to `mosaics_dir`, same file names) are moved with **the same
#' transformation as their orthomosaic**, so that the two products of a date keep exactly the same geometry; they are
#' written in `out_dir/dem/`. Their own geometry is not measured.
#'
#' @param mosaics_dir character. Folder of the orthomosaics (e.g. `out_dir/orthomosaics` of [generate_mosaics()]),
#'   or **one mosaic** (a `.tif` file; a date in its name is then not needed). One mosaic needs a `reference`.
#' @param out_dir character. Folder of the aligned mosaics. With one mosaic, also the path of the aligned file
#'   (a `.tif` name: written under this name; a folder: same name as the mosaic). The journal, tie points and grey
#'   references are written in its folder. The aligned file never replaces the mosaic.
#' @param mode character. Reference of each mosaic: `"fixed"` (default, one reference), `"previous"` or `"nearest"`
#'   (see Description).
#' @param method character. `"local"` (grid of tie points, mosaics warped) or `"global"` (one shift per mosaic, not
#'   resampled). See Description.
#' @param reference character. `"fixed"`: the reference raster (needed); `"nearest"`: folder of dated reference
#'   rasters; `"previous"`: the raster on which the first mosaic is aligned (without it, the series stays on the
#'   geometry of its first date).
#' @param dem `FALSE` (default), `TRUE` (folder `dem` next to `mosaics_dir`, as written by [generate_mosaics()]) or
#'   the folder of the elevation models: the elevation model of each mosaic (same file name) is moved with the
#'   transformation of its orthomosaic, in `out_dir/dem/`. Can be added afterwards: run again with `dem = TRUE`, the
#'   mosaics already aligned are not aligned again.
#' @param n_cores Parallel processes of AROSICS: an integer, or `"auto"` (default): the processors minus a few left
#'   free, limited by the memory (each process holds a copy of the matching band of the mosaic: about 2.5 GB for 300
#'   ha at 5 cm), at most 60 on Windows. The choice is printed for each mosaic.
#' @param ... Advanced options (an unknown name is an error): `ref_resolution` (0.5 m), `min_ref_coverage` (0.9),
#'   AROSICS parameters: `grid_res` (local only; 200: distance between tie points, in pixels of the mosaic),
#'   `window_size` (matching window, in pixels of the reference: 200 per tie point for `"local"`, 512 for the single
#'   window of `"global"`), `window_pos` (global only: `c(x, y)` centre of the matching window, in map units of the
#'   reference; default the centre of the overlap), `max_shift` (60 pixels), `max_iter` (100),
#'   `vector_map` (local only; TRUE: a JPEG map of the shifts measured, one arrow per valid tie point over the
#'   mosaic, `out_dir/tie_points/<mosaic>_vector_map.jpeg`; the zones without arrow have no valid tie point),
#'   `min_reliability` (reliability estimated by AROSICS, in %; local: 60, each tie point below it is rejected;
#'   lower it, e.g. to 30, when most tie points are rejected for reliability (AROSICS then says so in the log), at
#'   the risk of keeping more false matches; global: 50, the mosaic fails below it), `max_memory_gb` (memory AROSICS may
#'   use, for `n_cores = "auto"`; default 75 % of the RAM), `min_points` (local only; 10: fewer valid tie points =
#'   failure), `resampling` ("cubic"); `overwrite`
#'   (FALSE), `on_error` ("continue" or "stop"), `epochs` (names of the mosaics to align, default all),
#'   `share_by_chunk` (TRUE: one measure of the shifts per Time-SIFT chunk and reference, see Details), `plan`
#'   (`plan.csv` of [generate_mosaics()]; default: next to `mosaics_dir`), `max_candidates` (3).
#' @section Parameters of AROSICS in metres:
#' The parameters of AROSICS are given in pixels, as in AROSICS itself, but not all of the same image: `grid_res` in
#' pixels of the mosaic, `window_size` and `max_shift` in pixels of the reference, i.e. of its grey version at
#' `ref_resolution`. With mosaics at 5 cm and `ref_resolution = 0.5`:
#'
#' | Parameter | Value | Pixels of | In metres |
#' |---|---|---|---|
#' | `grid_res` | 200 | mosaic (0.05 m) | a tie point every 200 x 0.05 = 10 m |
#' | `window_size` (local) | 200 | reference (0.5 m) | matching windows of 200 x 0.5 = 100 m |
#' | `window_size` (global) | 512 | reference (0.5 m) | one window of 512 x 0.5 = 256 m |
#' | `max_shift` | 60 | reference (0.5 m) | shifts up to 60 x 0.5 = 30 m |
#'
#' For a value in metres: pixels = metres / pixel size, e.g. a tie point every 25 m on mosaics at 5 cm:
#' `grid_res = 25 / 0.05 = 500`. With another `ref_resolution`, `window_size` and `max_shift` cover another distance:
#' at `ref_resolution = 0.25`, `window_size = 200` is 50 m.
#' @details
#' **One transformation per chunk.** The mosaics of a Time-SIFT chunk of [generate_mosaics()] have the same geometry.
#' When its `plan.csv` is found (in the parent folder of `mosaics_dir`), the shifts are measured once per chunk and
#' reference, on the mosaic of the chunk covering the largest area (or the next ones, up to `max_candidates`, if it
#' fails), and applied to the other mosaics of the chunk: as many measures as chunks instead of dates. Column
#' `transform_from` of the journal: the mosaic on which the shifts were measured.
#' @return Invisibly, the journal (also in `out_dir/align_journal.csv`): a data.frame with one row per mosaic
#'   (`epoch`, `date`, `file`, `reference`, `method`, `status`: "anchor", "done" or "failed"; quality of the measure:
#'   `n_candidates` (local: tie points of the grid where a match was tried), `n_points` (local: valid tie points),
#'   `rejected_pct` (local: % of the candidates rejected), `reliability` (% estimated by AROSICS: median of the valid
#'   tie points for local, of the single window for global), `shift_x_m`, `shift_y_m` (median shift for local),
#'   `shift_max_m`, `coverage_ha`, `seconds`, `message`, `dem` (status of the elevation model), `versions` (canobsR,
#'   AROSICS, GDAL)). A warning lists the mosaics that failed. The same information is written in the metadata of
#'   each aligned GeoTIFF (`terra::describe(file)` in R, `gdalinfo`, or QGIS: Properties > Information).
#' @export
#' @examples
#' \dontrun{
#' # all the dates on a lidar surface model (mode "fixed", the default)
#' align_mosaics("D:/bouamir/2_mosaics/orthomosaics", "D:/bouamir/3_aligned",
#'               reference = "D:/bouamir/lidar/dsm_2022.tif")
#' # same, one global shift per mosaic (no warping)
#' align_mosaics("D:/bouamir/2_mosaics/orthomosaics", "D:/bouamir/3_aligned_global",
#'               reference = "D:/bouamir/lidar/dsm_2022.tif", method = "global")
#' # the first date on the lidar, then each date on the one before
#' align_mosaics("D:/bouamir/2_mosaics/orthomosaics", "D:/bouamir/3_aligned_previous",
#'               mode = "previous", reference = "D:/bouamir/lidar/dsm_2022.tif")
#' # each date on the closest of a set of dated references
#' align_mosaics("D:/bouamir/2_mosaics/orthomosaics", "D:/bouamir/3_aligned_refs",
#'               mode = "nearest", reference = "D:/bouamir/references")
#' # one mosaic, written under another name in another folder
#' align_mosaics("E:/mosa/20261015_CocoaForFlux_ORTHO.tif", "E:/mosa/aligned/20261015_CocoaForFlux_ORTHO_aligned.tif",
#'               reference = "D:/lidar/dsm.tif")
#' # with the elevation models of generate_mosaics(keep_dem = TRUE), moved like their orthomosaic
#' align_mosaics("D:/bouamir/2_mosaics/orthomosaics", "D:/bouamir/3_aligned",
#'               reference = "D:/bouamir/lidar/dsm_2022.tif", dem = TRUE)
#' }
align_mosaics <- function(mosaics_dir, out_dir, mode = c("fixed", "previous", "nearest"),
                          method = c("local", "global"), reference = NULL, dem = FALSE, n_cores = "auto", ...) {
   mode <- match.arg(mode)
   method <- match.arg(method)
   dots <- list(...)
   bad <- setdiff(names(dots), names(.align_options))
   if (length(bad)) stop("Unknown option(s): ", paste(bad, collapse = ", "), ". Options: ",
                         paste(names(.align_options), collapse = ", "), " (see ?align_mosaics).", call. = FALSE)
   if (method == "global") {
      if (!"window_size" %in% names(dots)) dots$window_size <- 512L       # one window for the whole mosaic
      ignored <- intersect(names(dots), c("grid_res", "min_points", "vector_map"))
      if (length(ignored)) warning(paste(ignored, collapse = ", "), ": only used by method = \"local\"", call. = FALSE)
   } else {
      ignored <- intersect(names(dots), "window_pos")
      if (length(ignored)) warning(paste(ignored, collapse = ", "), ": only used by method = \"global\"", call. = FALSE)
   }
   opt <- utils::modifyList(.align_options, dots, keep.null = TRUE)
   if (!is.null(opt$window_pos)) opt$window_pos <- as.list(as.numeric(opt$window_pos))
   opt$on_error <- match.arg(opt$on_error, c("continue", "stop"))
   is_tif <- function(p) grepl("\\.tiff?$", p, ignore.case = TRUE)
   single <- file.exists(mosaics_dir) && !dir.exists(mosaics_dir)       # one mosaic
   out_file <- NULL
   if (single) {
      if (!is_tif(mosaics_dir)) stop("mosaics_dir: a folder of mosaics, or one mosaic (.tif): ", mosaics_dir, call. = FALSE)
      if (is.null(reference)) stop("One mosaic: give the reference to align it on (reference = \"...tif\").",
                                   call. = FALSE)
      out_file <- if (is_tif(out_dir)) out_dir else file.path(out_dir, basename(mosaics_dir))
      if (.same_dir(out_file, mosaics_dir))
         stop("The aligned file would replace the mosaic (", mosaics_dir, "): give another name or folder in out_dir.",
              call. = FALSE)
      out_dir <- dirname(out_file)
      dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
      out_file <- file.path(normalizePath(out_dir, winslash = "/"), basename(out_file))
   } else {
      if (!dir.exists(mosaics_dir)) stop("Folder or file not found: ", mosaics_dir, call. = FALSE)
      if (is_tif(out_dir)) stop("out_dir: a folder for the aligned mosaics of a folder (a .tif name only for one mosaic).",
                                call. = FALSE)
      .check_not_inside(out_dir, mosaics_dir, "the aligned mosaics would replace the mosaics")
   }
   mosaics_folder <- if (single) dirname(normalizePath(mosaics_dir, winslash = "/")) else mosaics_dir
   dem_dir <- .dem_dir(dem, file.path(dirname(normalizePath(mosaics_folder, winslash = "/")), "dem"),
                       "next to the mosaics (keep_dem = TRUE of generate_mosaics())")
   if (!is.null(dem_dir)) .check_not_inside(file.path(out_dir, "dem"), dem_dir,
                                            "the aligned elevation models would replace the elevation models")
   if (mode == "fixed" && (is.null(reference) || !file.exists(reference) || dir.exists(reference)))
      stop(if (is.null(reference)) "A reference is needed: " else paste0("Reference not found: ", reference, ". "),
           "mode = \"fixed\" (the default) aligns the mosaics on one well georeferenced raster: ",
           "reference = \"...tif\" (a lidar model, an orthophoto with ground control points...). Without one, ",
           "mode = \"previous\" aligns the series on its first date (see ?align_mosaics).", call. = FALSE)
   if (mode == "previous" && is.null(reference) && !single)
      message("mode = \"previous\" without reference: the first date is the anchor, not moved; the series is ",
              "aligned on its geometry (GPS of the drone on that date).")
   if (mode == "nearest" && (is.null(reference) || !dir.exists(reference)))
      stop("mode = \"nearest\": give the folder of dated reference rasters (reference = \"...\").", call. = FALSE)
   if (mode == "previous" && !is.null(reference) && !file.exists(reference))
      stop("Reference not found: ", reference, call. = FALSE)
   dir.create(file.path(out_dir, "logs"), recursive = TRUE, showWarnings = FALSE)
   np <- function(p) if (is.null(p)) NULL else normalizePath(p, winslash = "/")
   rule <- strrep("=", 100)
   message(rule, "\nalign_mosaics(): ", np(mosaics_dir), "\n  -> ", if (single) out_file else np(out_dir),
           "\n  method ", method, ", mode ", mode,
           if (!is.null(reference)) paste0(", reference ", reference), "\n", rule)
   old <- options(canobsR.call_log = file.path(out_dir, "logs", "align.log")); on.exit(options(old), add = TRUE)
   args <- c(list("align", "align_series", mosaics_dir = np(mosaics_dir), out_dir = np(out_dir), mode = mode,
                  method = method,
                  reference = np(reference), dem_dir = dem_dir, n_cores = n_cores,
                  provenance = .provenance(), out_file = out_file), opt)
   if (!is.null(opt$epochs)) args$epochs <- as.list(opt$epochs)
   # plan of generate_mosaics(): next to the mosaics folder (out_dir/plan.csv, mosaics in out_dir/orthomosaics)
   if (single) args$plan <- NULL
   else if (is.null(opt$plan)) {
      p <- file.path(dirname(normalizePath(mosaics_dir, winslash = "/")), "plan.csv")
      if (file.exists(p)) args$plan <- p
   } else args$plan <- np(opt$plan)
   rows <- do.call(.canobs_call, args)
   jr <- do.call(rbind, lapply(rows, function(r) as.data.frame(lapply(r, function(v) if (is.null(v)) NA else v),
                                                            stringsAsFactors = FALSE)))
   for (k in c("n_candidates", "n_points", "rejected_pct", "reliability", "shift_x_m", "shift_y_m", "shift_max_m",
               "coverage_ha", "seconds"))
      if (k %in% names(jr)) jr[[k]] <- suppressWarnings(as.numeric(jr[[k]]))
   f_jr <- file.path(out_dir, "align_journal.csv")
   bad <- jr$status == "failed"
   if (any(bad)) warning(sum(bad), " mosaic(s) NOT aligned (status \"failed\"): ", paste(jr$epoch[bad], collapse = ", "),
                         ". They are not in ", out_dir, ": the next steps (aggregate_mosaics()) will not have them. ",
                         "Causes in column message of ", f_jr, "; run again to retry them.", call. = FALSE)
   if (!is.null(dem_dir) && "dem" %in% names(jr)) {
      bad <- !is.na(jr$dem) & grepl("^failed", jr$dem)
      if (any(bad)) warning(sum(bad), " elevation model(s) not aligned: ", paste(jr$epoch[bad], collapse = ", "),
                            " (column dem of ", f_jr, ").", call. = FALSE)
   }
   invisible(jr)
}

# Refuses an output folder equal to, or inside, a folder of inputs: the inputs are never overwritten
.check_not_inside <- function(out, src, why) {
   o <- normalizePath(out, winslash = "/", mustWork = FALSE); i <- normalizePath(src, winslash = "/", mustWork = FALSE)
   if (.is_windows()) { o <- tolower(o); i <- tolower(i) }
   o <- sub("/+$", "", o); i <- sub("/+$", "", i)
   if (o == i || startsWith(o, paste0(i, "/")))
      stop("The output folder (", out, ") is the folder of the inputs (", src, ") or inside it: ", why,
           ". Give another output folder.", call. = FALSE)
   invisible(TRUE)
}

# Folder of the elevation models: dem = FALSE (none), TRUE (default folder) or a folder
.dem_dir <- function(dem, default, where) {
   if (isFALSE(dem) || is.null(dem)) return(NULL)
   d <- if (isTRUE(dem)) default else dem
   if (!is.character(d) || length(d) != 1) stop("dem: FALSE, TRUE or the folder of the elevation models.", call. = FALSE)
   if (!dir.exists(d)) stop("dem = TRUE: no folder of elevation models ", if (isTRUE(dem)) paste0(where, ": "), d,
                            if (isTRUE(dem)) ". Give the folder: dem = \"...\"", call. = FALSE)
   normalizePath(d, winslash = "/")
}
