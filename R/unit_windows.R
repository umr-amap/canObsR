# Unit windows: a square image of each tree crown on each mosaic of a series (labelling of phenophases).
# R prepares the crowns (selection, outlines, file names from the layout); canobspy.unit_windows reads the windows
# and writes the images, in parallel.

.unit_windows_options <- list(layer = NULL, pattern = NULL, epochs = NULL,
                              overwrite = FALSE,
                             no_data = "image", min_coverage = 0, header = TRUE, outline = "red", outline_width = 2,
                             format = "jpeg", quality = 90, background = c(255, 0), chunk = 200)

# fields of the mosaic in the layout (filled by canobspy, mosaic after mosaic)
.uw_mosaic_keys <- c("epoch", "date", "year", "drone", "mosaic")

#' Unit windows: a time series of images of each tree crown
#'
#' @description
#' Cuts, in each orthomosaic of `mosaics_dir` (typically the aligned mosaics of [align_mosaics()]), a square image
#' (a "unit window") around each crown of a polygon file, with the outline of the crown in red. The series of images
#' of a crown are used to label its phenophases (leaf flush, flowering, leaf loss...): they are far easier to handle
#' than the whole mosaics.
#'
#' * **Window**: the bounding box of the crown, made square (its longest side) and enlarged by `buffer` metres on
#'   each side. The image is `size` pixels wide (the window is read at that size: average of the pixels of the
#'   mosaic), with a header line: date (and drone), species, id and width of the window in metres.
#' * **Selection**: all the mosaics and all the crowns by default; dates between `from` and `to`, crowns of `ids`
#'   or of `species` (or both). Any other selection: give an `sf` object already filtered as `crowns`.
#' * **Files**: `layout` sets the sub-folders and the names (section Layout). The id, the species and the date are
#'   in the file name by default, so that an image keeps its meaning when it is moved.
#' * **No data**: a crown outside a mosaic, or on its background (white or black pixels), gets an image "NO DATA"
#'   (or none, option `no_data = "skip"`), so that each crown has a complete series.
#' * **Run again**: the images already made are skipped (each output folder is listed once). After new flights,
#'   new crowns or an interruption, the same call only makes the missing images.
#' * **Speed**: only the window of each crown is read in the mosaics (never the whole mosaic); the crowns are
#'   processed in groups of neighbours (blocks of the mosaic read once for several crowns), the groups in parallel
#'   (`n_cores`). Progress is printed after each mosaic, and every 30 seconds in between.
#'
#' Mosaic names: `<site>_<YYYYMMDD>[_<drone>].tif` (names of [generate_mosaics()] and [align_mosaics()]); the date
#' is also found in other names (`20250115_aligned_local.tif`). In the names of the versions before 1.0, a date
#' `99YYMMDD` is a flight of the dock station on `20YYMMDD`: epoch `20YYMMDD_dockStation`. The option `pattern`
#' selects the files when the folder holds other rasters. The crowns are reprojected to the system of the mosaics
#' if needed.
#'
#' @section Layout:
#' A path relative to `out_dir`, without extension: `/` separates the sub-folders, and `{...}` are replaced for each
#' crown and mosaic. The extension (`.jpeg`) is added.
#'
#' * Crown: `{id}`, `{species}` (the columns `tree_col` and `species_col`), or any column of the crown file (e.g.
#'   `{family}`, `{genus}`). Missing values give `indet`; characters not allowed in file names (`/ \ : * ? " < > |`)
#'   are replaced by `-`.
#' * Mosaic: `{epoch}` (date and drone: `20250115` or `20250115_Matrice4E`), `{date}` (`YYYYMMDD`), `{year}`,
#'   `{drone}` (empty for the main drone), `{mosaic}` (file name without `.tif`). The layout must contain `{epoch}`,
#'   `{date}` or `{mosaic}`, and tell the crowns apart (`{id}`).
#'
#' | `layout` | Files (crown 2603 of *Klainedoxa gabonensis*, flight of 15 Jan 2025) |
#' |---|---|
#' | `"{species}/ID_{id}_{species}_{epoch}"` (default) | `Klainedoxa gabonensis/ID_2603_Klainedoxa gabonensis_20250115.jpeg` |
#' | `"ID_{id}_{species}/ID_{id}_{species}_{epoch}"` | one folder per crown: `ID_2603_Klainedoxa gabonensis/ID_2603_Klainedoxa gabonensis_20250115.jpeg` |
#' | `"{epoch}/ID_{id}_{species}"` | one folder per date: `20250115/ID_2603_Klainedoxa gabonensis.jpeg` |
#' | `"{family}/{genus}/{species}/ID_{id}_{epoch}"` | taxonomy: `Irvingiaceae/Klainedoxa/Klainedoxa gabonensis/ID_2603_20250115.jpeg` |
#' | `"{species}/{year}/ID_{id}_{epoch}"` | species, then year: `Klainedoxa gabonensis/2025/ID_2603_20250115.jpeg` |
#' | `"ID_{id}_{species}_{epoch}"` | all in `out_dir` |
#'
#' @param mosaics_dir character. Folder of the mosaics (`.tif`, a date `YYYYMMDD` in their names).
#' @param crowns Path of the crown polygons (`.gpkg`, `.shp` or any format read by [sf::read_sf()]), or an `sf`
#'   object. One polygon (or multipolygon) per crown, with a column of tree identifiers (`tree_col`) and, for the
#'   default layout, of species (`species_col`).
#' @param out_dir character. Root folder of the images.
#' @param tree_col character. Column of the identifiers of the trees (one per crown): `{id}` in the layout, values
#'   of `ids`.
#' @param species_col character. Column of the species: `{species}` in the layout, values of `species`, title of the
#'   images. Missing values give `indet`.
#' @param layout character. Sub-folders and file names (section Layout and `vignette("Unit-windows")`).
#' @param from,to Dates (`Date`, `"2025-01-15"` or `"20250115"`): only the mosaics between them (included). NULL:
#'   no limit.
#' @param ids Identifiers of the crowns to process (values of the column `tree_col`). NULL: all.
#' @param species Species to process (values of the column `species_col`). NULL: all.
#' @param buffer numeric. Margin around the crown, in metres.
#' @param size integer. Width of the images in pixels (without the header line).
#' @param n_cores Number of parallel processes, or `"auto"` (processors minus a few, at most 16).
#' @param ... Advanced options (an unknown name is an error):
#'   * `layer`: layer of a GeoPackage with several layers;
#'   * `pattern`: regular expression the file names of the mosaics must match, when the folder holds other
#'     rasters (e.g. `"_aligned_local\\.tif$"`);
#'   * `epochs`: epochs (e.g. `"20250115"`) or names of the mosaics (without `.tif`) to process, instead of
#'     `from` / `to`;
#'   * `overwrite` (FALSE): make again the images that exist;
#'   * `no_data` (`"image"`: an image "NO DATA"; `"skip"`: no image), `min_coverage` (0: minimum fraction of the
#'     crown covered by mosaic pixels; below it, no data), `background` (`c(255, 0)`: values of the background of the
#'     mosaics in the 3 bands);
#'   * `header` (TRUE), `outline` (`"red"`, any R colour), `outline_width` (2 pixels), `format` (`"jpeg"`, `"jpg"`
#'     or `"png"`), `quality` (90, JPEG);
#'   * `chunk` (200): crowns per group processed by a process.
#' @return Invisibly, a data.frame with one row per crown and mosaic: `id`, `species`, `epoch`, `date`, `mosaic`,
#'   `file`, `status` (`"done"`, `"exists"`, `"no data"`, `"failed"`) and `coverage` (fraction of the crown covered by
#'   mosaic pixels; NA for the images that existed). A warning lists the images that failed.
#'
#'   The coordinates of each image are in its comment (JPEG) or description (PNG): geotransform of the map, below the
#'   header line.
#' @seealso `vignette("Unit-windows")`; [align_mosaics()] for the mosaics, [aggregate_mosaics()] for lighter whole
#'   mosaics.
#' @export
#' @examples
#' \dontrun{
#' # all the crowns on all the aligned mosaics: one folder per species
#' extract_unit_windows("D:/bouamir/3_aligned", "D:/bouamir/crowns.gpkg", "D:/bouamir/unit_windows",
#'                      tree_col = "id", species_col = "tx_sp_lvl")
#'
#' # one folder per tree, flights of 2025, two species
#' uw <- extract_unit_windows("D:/bouamir/3_aligned", "D:/bouamir/crowns.gpkg", "D:/bouamir/unit_windows",
#'                            tree_col = "id", species_col = "tx_sp_lvl",
#'                            layout = "ID_{id}_{species}/ID_{id}_{species}_{epoch}",
#'                            from = "2025-01-01", to = "2025-12-31",
#'                            species = c("Klainedoxa gabonensis", "Erythrophleum suaveolens"))
#' table(uw$status)
#'
#' # a few crowns, any selection made in R; one folder per species and year
#' cr <- sf::read_sf("D:/bouamir/crowns.gpkg")
#' extract_unit_windows("D:/bouamir/3_aligned", cr[cr$tax_gen %in% "Dialium", ], "D:/bouamir/unit_windows_dialium",
#'                      tree_col = "id", species_col = "tx_sp_lvl", layout = "{species}/{year}/ID_{id}_{epoch}")
#' }
extract_unit_windows <- function(mosaics_dir, crowns, out_dir, tree_col = "id", species_col = "species",
                                 layout = "{species}/ID_{id}_{species}_{epoch}",
                                 from = NULL, to = NULL, ids = NULL, species = NULL, buffer = 10, size = 800,
                                 n_cores = "auto", ...) {
   dots <- list(...)
   bad <- setdiff(names(dots), names(.unit_windows_options))
   if (length(bad)) stop("Unknown option(s): ", paste(bad, collapse = ", "), ". Options: ",
                         paste(names(.unit_windows_options), collapse = ", "), " (see ?extract_unit_windows).", call. = FALSE)
   opt <- utils::modifyList(.unit_windows_options, dots, keep.null = TRUE)
   if (!dir.exists(mosaics_dir)) stop("Folder not found: ", mosaics_dir, call. = FALSE)
   for (a in c("tree_col", "species_col")) {
      v <- get(a)
      if (!is.character(v) || length(v) != 1 || !nzchar(v)) stop(a, ": the name of one column of the crowns.", call. = FALSE)
   }
   if (!(identical(n_cores, "auto") || (is.numeric(n_cores) && length(n_cores) == 1 && n_cores >= 1)))
      stop("n_cores: \"auto\" or a number of processes.", call. = FALSE)
   if (!is.numeric(buffer) || buffer < 0) stop("buffer: a margin in metres (>= 0).", call. = FALSE)
   if (!is.numeric(size) || size < 32) stop("size: the width of the images in pixels (>= 32).", call. = FALSE)
   date_from <- .uw_date(from, "from"); date_to <- .uw_date(to, "to")
   if (!is.null(date_from) && !is.null(date_to) && date_from > date_to) stop("from is after to.", call. = FALSE)

   cr <- .uw_read_crowns(crowns, opt$layer)
   cr <- .uw_select(cr, ids, species, tree_col, species_col)
   cr <- .uw_polygons(cr, tree_col)
   df <- sf::st_drop_geometry(cr)
   paths <- .uw_paths(df, layout, tree_col, species_col)
   sp <- if (species_col %in% names(df)) .uw_clean(df[[species_col]], strict = FALSE) else NULL
   labels <- paste0(if (is.null(sp)) "" else paste0(sp, " | "), "ID ", df[[tree_col]])
   crs <- sf::st_crs(cr)
   wkt <- sf::st_as_text(sf::st_geometry(cr), digits = 15)

   dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
   out_dir <- normalizePath(out_dir, winslash = "/")
   res <- .canobs_call("unit_windows", "extract_series",
                       mosaics_dir = normalizePath(mosaics_dir, winslash = "/"), out_dir = out_dir,
                       wkt = as.list(wkt), paths = as.list(paths), labels = as.list(labels),
                       crs = if (is.na(crs)) NULL else crs$wkt, date_from = date_from, date_to = date_to,
                       pattern = opt$pattern, epochs = if (is.null(opt$epochs)) NULL else as.list(as.character(opt$epochs)),
                       buffer = buffer, size = as.integer(size), format = opt$format, quality = opt$quality,
                       header = opt$header, outline = as.list(as.integer(grDevices::col2rgb(opt$outline)[, 1])),
                       outline_width = opt$outline_width, no_data = opt$no_data, min_coverage = opt$min_coverage,
                       background = as.list(opt$background), overwrite = opt$overwrite, n_cores = n_cores,
                       chunk = as.integer(opt$chunk), provenance = .provenance())

   # one row per crown and mosaic (mosaic after mosaic, as returned by canobspy)
   mos <- res$mosaics
   nm <- length(mos); nc <- nrow(df)
   field <- function(k) vapply(mos, function(m) as.character(m[[k]]), "")
   files <- unlist(lapply(mos, function(m) {
      p <- paths
      for (k in .uw_mosaic_keys) p <- gsub(paste0("{", k, "}"), m[[k]], p, fixed = TRUE)
      p
   }), use.names = FALSE)
   num <- function(x) vapply(x, function(v) if (is.null(v)) NA_real_ else as.numeric(v), 0)
   out <- data.frame(id = rep(df[[tree_col]], nm), stringsAsFactors = FALSE)
   if (!is.null(sp)) out$species <- rep(sp, nm)
   out$epoch <- rep(field("epoch"), each = nc)
   out$date <- as.Date(rep(field("date"), each = nc), format = "%Y%m%d")
   out$mosaic <- rep(basename(field("path")), each = nc)
   out$file <- file.path(out_dir, paste0(files, res$ext))
   out$status <- vapply(res$status, function(v) if (is.null(v)) NA_character_ else v, "")
   out$coverage <- num(res$coverage)
   bad <- out$status %in% "failed"
   if (any(bad)) warning(sum(bad), " unit window(s) failed, on ", length(unique(out$mosaic[bad])), " mosaic(s): ",
                         paste(utils::head(unique(out$mosaic[bad]), 5), collapse = ", "),
                         " (see the messages above; out$status == \"failed\").", call. = FALSE)
   invisible(out)
}

# "YYYYMMDD" from a Date, "2025-01-15" or "20250115"; NULL stays NULL
.uw_date <- function(x, what) {
   if (is.null(x)) return(NULL)
   if (length(x) != 1 || is.na(x)) stop(what, ": one date.", call. = FALSE)
   d <- if (inherits(x, "Date")) x else {
      x <- as.character(x)
      if (grepl("^[0-9]{8}$", x)) as.Date(x, format = "%Y%m%d")
      else if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)) as.Date(x, format = "%Y-%m-%d") else NA
   }
   if (is.na(d)) stop(what, ": date not understood (\"", x, "\"); give \"2025-01-15\" or \"20250115\".", call. = FALSE)
   format(d, "%Y%m%d")
}

.uw_read_crowns <- function(crowns, layer = NULL) {
   if (inherits(crowns, "sf")) return(crowns)
   if (!is.character(crowns) || length(crowns) != 1)
      stop("crowns: the path of a polygon file (.gpkg, .shp) or an sf object.", call. = FALSE)
   if (!file.exists(crowns)) stop("File not found: ", crowns, call. = FALSE)
   if (is.null(layer)) {
      lyr <- sf::st_layers(crowns)$name
      if (length(lyr) > 1) stop(crowns, " has several layers (", paste(lyr, collapse = ", "),
                                "): choose one with layer = \"...\".", call. = FALSE)
      sf::read_sf(crowns)
   } else sf::read_sf(crowns, layer = layer)
}

.uw_select <- function(cr, ids, species, tree_col, species_col) {
   cols <- setdiff(names(cr), attr(cr, "sf_column"))
   if (!tree_col %in% cols)
      stop("No column \"", tree_col, "\" (identifiers of the crowns) in the crowns. Columns: ", paste(cols, collapse = ", "),
           ". Give the right one with tree_col = \"...\".", call. = FALSE)
   if (anyNA(cr[[tree_col]])) stop(sum(is.na(cr[[tree_col]])), " crown(s) without identifier (", tree_col, " = NA).", call. = FALSE)
   if (!is.null(ids)) {
      miss <- setdiff(as.character(ids), as.character(cr[[tree_col]]))
      if (length(miss)) warning(length(miss), " id(s) not found in the crowns: ", paste(utils::head(miss, 10), collapse = ", "),
                                call. = FALSE)
      cr <- cr[as.character(cr[[tree_col]]) %in% as.character(ids), ]
   }
   if (!is.null(species)) {
      if (!species_col %in% cols)
         stop("No column \"", species_col, "\" (species) in the crowns. Columns: ", paste(cols, collapse = ", "),
              ". Give the right one with species_col = \"...\".", call. = FALSE)
      miss <- setdiff(species, cr[[species_col]])
      if (length(miss)) warning("Species not found in the crowns: ", paste(miss, collapse = ", "), call. = FALSE)
      cr <- cr[cr[[species_col]] %in% species, ]
   }
   if (!nrow(cr)) stop("No crown left after the selection (ids, species).", call. = FALSE)
   cr
}

# polygons and multipolygons only, valid, 2D; the others are dropped with a warning
.uw_polygons <- function(cr, tree_col) {
   cr <- sf::st_zm(cr)
   empty <- sf::st_is_empty(cr)
   valid <- sf::st_is_valid(cr)
   if (any(!valid %in% TRUE & !empty)) cr <- sf::st_make_valid(cr)
   g <- sf::st_geometry(cr)
   type <- as.character(sf::st_geometry_type(g))
   for (j in which(type == "GEOMETRYCOLLECTION")) {         # left by st_make_valid: keep its polygons
      p <- sf::st_collection_extract(g[j], "POLYGON", warn = FALSE)
      g[j] <- if (length(p)) sf::st_union(p) else sf::st_polygon()
   }
   sf::st_geometry(cr) <- g
   keep <- as.character(sf::st_geometry_type(cr)) %in% c("POLYGON", "MULTIPOLYGON") & !sf::st_is_empty(cr)
   if (any(!keep)) {
      warning(sum(!keep), " crown(s) without a polygon (empty, point or line), left out: ", tree_col, " ",
              paste(utils::head(cr[[tree_col]][!keep], 10), collapse = ", "), call. = FALSE)
      cr <- cr[keep, ]
   }
   if (!nrow(cr)) stop("No crown polygon.", call. = FALSE)
   cr
}

# values usable in a file or folder name: NA or empty -> "indet"; / \ : * ? " < > | { } and control characters -> "-"
.uw_clean <- function(v, strict = TRUE) {
   v <- as.character(v)
   v[is.na(v) | !nzchar(trimws(v))] <- "indet"
   if (!strict) return(v)
   v <- trimws(gsub("[][/\\\\:*?\"<>|{}[:cntrl:]]", "-", v))
   v <- sub("[. ]+$", "", v)                         # Windows: no dot or space at the end of a name
   v[!nzchar(v)] <- "indet"
   v
}

# Path of each crown relative to out_dir, without extension; the fields of the mosaic stay as {epoch}, {date}, ...
.uw_paths <- function(df, layout, tree_col = "id", species_col = "species") {
   if (!is.character(layout) || length(layout) != 1 || !nzchar(layout))
      stop("layout: one character string, e.g. \"{species}/ID_{id}_{species}_{epoch}\".", call. = FALSE)
   layout <- gsub("/+", "/", gsub("\\\\", "/", layout))
   layout <- sub("\\.(jpe?g|png)$", "", sub("^/", "", sub("/$", "", layout)), ignore.case = TRUE)
   if (grepl("^[A-Za-z]:", layout) || any(strsplit(layout, "/")[[1]] %in% c(".", "..", "")))
      stop("layout is a path inside out_dir (folders separated by /), not \"", layout, "\".", call. = FALSE)
   m <- gregexpr("\\{[^{}]*\\}", layout)
   ph <- regmatches(layout, m)[[1]]
   lit <- regmatches(layout, m, invert = TRUE)[[1]]
   keys <- substring(ph, 2, nchar(ph) - 1)
   if (!any(c("epoch", "date", "mosaic") %in% keys))
      stop("The layout must contain {epoch} (or {date}, {mosaic}): otherwise the images of all the dates would have ",
           "the same name. E.g. \"{species}/ID_{id}_{species}_{epoch}\".", call. = FALSE)
   if (any(grepl("[{}]", lit))) stop("Unmatched { or } in the layout: \"", layout, "\".", call. = FALSE)
   col_of <- function(k) if (k == "id") tree_col else if (k == "species") species_col else k
   fields <- setdiff(keys, .uw_mosaic_keys)
   unknown <- fields[!vapply(fields, function(k) col_of(k) %in% names(df), TRUE)]
   if (length(unknown))
      stop("Unknown in the layout: ", paste0("{", unknown, "}", collapse = ", "), ". Available: ",
           paste0("{", c(.uw_mosaic_keys, "id", "species", setdiff(names(df), c(tree_col, species_col))), "}", collapse = ", "),
           if ("species" %in% unknown) paste0(". No column \"", species_col, "\": species_col = \"...\" names the column of the species") else "",
           ".", call. = FALSE)
   out <- rep(lit[1], nrow(df))
   for (j in seq_along(keys)) {
      val <- if (keys[j] %in% .uw_mosaic_keys) ph[j] else .uw_clean(df[[col_of(keys[j])]])
      out <- paste0(out, val, if (j + 1 <= length(lit)) lit[j + 1] else "")
   }
   key <- if (.Platform$OS.type == "windows") tolower(out) else out
   dup <- duplicated(key) | duplicated(key, fromLast = TRUE)
   if (any(dup))
      stop(sum(dup), " crowns would write the same images (", tree_col, " ",
           paste(utils::head(unique(df[[tree_col]][dup]), 10), collapse = ", "), "): put {id} in the layout",
           if (anyDuplicated(df[[tree_col]])) ", and remove the duplicated identifiers" else "", ".", call. = FALSE)
   out
}
