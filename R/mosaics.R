# Long series of drone flights: processing plan (chunks of dates) and generation of the orthomosaics, chunk by
# chunk, with a journal that allows to resume where a run stopped.

.flights_table <- function(flights_dir) {
   fl <- .canobs_call("flights", "list_flights", flights_dir = normalizePath(flights_dir, winslash = "/"), .echo = FALSE)
   if (!length(fl)) stop("No subfolder in ", flights_dir, call. = FALSE)
   data.frame(folder = vapply(fl, function(x) x$folder, ""),
              date = vapply(fl, function(x) if (is.null(x$date)) NA_character_ else x$date, ""),
              drone = vapply(fl, function(x) x$drone, ""),
              epoch = vapply(fl, function(x) if (is.null(x$epoch)) NA_character_ else x$epoch, ""),
              n_images = vapply(fl, function(x) as.integer(x$n_images), 0L),
              stringsAsFactors = FALSE)
}

.drone_label <- function(d) ifelse(nzchar(d), d, "main drone")

# Flight folders given by their full paths (anywhere): same columns as .flights_table(), plus path
.folders_info <- function(paths) {
   fl <- .canobs_call("flights", "folders_info", paths = as.list(paths), .echo = FALSE)
   data.frame(path = vapply(fl, function(x) x$path, ""), folder = vapply(fl, function(x) x$folder, ""),
              epoch = vapply(fl, function(x) if (is.null(x$epoch)) NA_character_ else x$epoch, ""),
              n_images = vapply(fl, function(x) as.integer(x$n_images), 0L), stringsAsFactors = FALSE)
}

# An epoch names a mosaic (<site_name>_<epoch>.tif): its date YYYYMMDD, then optionally _<drone>
.check_epochs <- function(epoch, folder) {
   ok <- grepl("^[0-9]{8}(_[A-Za-z0-9-]+)?$", epoch) &
      !is.na(as.Date(substr(epoch, 1, 8), format = "%Y%m%d"))
   if (any(!ok)) stop("Epoch(s) not valid in the plan: ", paste0(folder[!ok], " -> \"", epoch[!ok], "\"", collapse = ", "),
                      ". An epoch is the date YYYYMMDD of the mosaic, optionally followed by _<drone> ",
                      "(e.g. 20250101 or 20250115_M4E).", call. = FALSE)
   invisible(TRUE)
}
.date_of_epoch <- function(epoch) substr(epoch, 1, 8)
.drone_of_epoch <- function(epoch) sub("^[0-9]{8}_?", "", epoch)

# x split into ceiling(length(x) / size) groups of nearly equal sizes: round robin (random order) or consecutive
.split_even <- function(x, size, consecutive = FALSE) {
   k <- ceiling(length(x) / size)
   if (consecutive) split(x, cut(seq_along(x), k, labels = FALSE)) else split(x, rep_len(seq_len(k), length(x)))
}

#' Plan the processing of a long series of flights in chunks of dates
#'
#' @description
#' Time-SIFT processes several dates together (one photogrammetric block), which makes their mosaics consistent
#' with each other; but a block of 100 dates would not fit in memory. The dates of a site are therefore processed by
#' chunks of `chunk_size` dates. `plan_mosaics()` decides these chunks, writes them in `out_dir/plan.csv` and returns
#' the plan, which is then given to [generate_mosaics()]:
#'
#' ```
#' plan <- plan_mosaics(flights_dir, out_dir)     # look at it, edit it if needed
#' generate_mosaics(plan)
#' ```
#'
#' The plan is a table with one row per flight folder; it can be edited (in R, or `plan.csv` in a spreadsheet) or
#' made by hand, before its chunks are processed: see section Plan made or edited by hand.
#'
#' * **Drones**: by default, a chunk only contains flights of the same drone (cameras with different colours and
#'   geometry in one block degrade the colour calibration and the matching). `split_drones = FALSE` allows mixed
#'   chunks (with a warning).
#' * **Order**: `"random"` (default) spreads the dates of each chunk over the whole period (seasons, years), so that
#'   every chunk contains varied conditions; `"chronological"` makes chunks of consecutive dates.
#' * **New flights**: when the plan already exists, the chunks already planned are kept as they are, and the new
#'   dates make new chunks: run `plan_mosaics()` again, then [generate_mosaics()].
#'
#' The flight folders are named `<prefix>_<YYYYMMDD>[_<drone>]`, e.g. `RGB_20250101` (main drone of the site) and
#' `RGB_20250115_Matrice4E`. A mosaic is made for each epoch: by default the date of the folder name, followed by the
#' drone if the folder names one (`20250101`, `20250115_Matrice4E`). All the images of a folder make one mosaic,
#' whatever the dates of the images (a flight finished the next day, e.g. after rain, gives one mosaic):
#' [check_flights()] reports the folders whose images were taken on several days. The column `epoch` of the plan
#' can be edited (see below).
#'
#' The flight folders are never moved, renamed or modified: the plan only refers to them (column `path`).
#'
#' @param flights_dir character. Folder with one subfolder per flight (see [check_flights()]).
#' @param out_dir character. Output folder of the series (the plan is written in `out_dir/plan.csv`).
#' @param chunk_size integer. Maximum number of dates per chunk.
#' @param split_drones logical. Never mix drones in a chunk.
#' @param order character. `"random"` or `"chronological"`.
#' @param seed integer. Seed of the random order (same plan when run again).
#' @param overwrite logical. Plans again all the dates (the chunks already planned are not kept).
#' @param settings the result of [suggest_settings()]: its `chunk_size` is used if `chunk_size` is not given.
#' @return The plan (class `canobs_plan`, printed as a summary per chunk): a data.frame with one row per flight
#'   folder: `chunk`, `epoch` (name of the mosaic), `date` and `drone` (of the epoch), `folder`, `n_images`,
#'   `flights_dir`, `path` (full path of the flight folder). Its folder of results is kept (`attr(plan, "out_dir")`).
#'
#' @section Plan made or edited by hand:
#' [generate_mosaics()] takes the plan as an R table or as the path of a CSV file. Only two columns are needed:
#' `chunk` (any name) and `path` (full path of the flight folder). The flight folders can then be anywhere, e.g. in
#' the folders of several sectors of a site, without reorganising them; two of them can have the same name. Instead
#' of `path`, `folder` (name of the flight folder) and `flights_dir` (folder that contains it, as a column or given to
#' [generate_mosaics()]) are also accepted. The other columns are filled from the folders: `epoch`, `date`, `drone`,
#' `n_images`.
#'
#' **Epoch**: by default the date (and drone) of the folder name. A value given in the column `epoch` replaces it:
#' the date `YYYYMMDD` of the mosaic, optionally followed by `_<drone>`. Several folders of the same epoch make one
#' mosaic, and must be in the same chunk; e.g. a flight started on 27/03 and finished on 28/03 in two folders
#' `RGB_20230327` and `RGB_20230328`: epoch `20230327` for both, one mosaic `20230327`. The epochs edited are kept
#' when `plan_mosaics()` is run again (new flights). Edit only the chunks not processed yet: the chunks already
#' processed keep their mosaics.
#'
#' ```
#' plan <- plan_mosaics(flights_dir, out_dir)
#' plan$chunk[plan$epoch == "20230105"] <- "chunk_002"      # move a date to another chunk
#' plan$epoch[plan$folder == "RGB_20230328"] <- "20230327"   # one mosaic with the folder of the day before,
#' plan$chunk[plan$epoch == "20230327"] <- plan$chunk[plan$folder == "RGB_20230327"]   # in the same chunk
#' generate_mosaics(plan)
#'
#' generate_mosaics("D:/site/my_plan.csv", out_dir)         # a plan made in a spreadsheet (columns chunk, path)
#' ```
#' @export
#' @examples
#' \dontrun{
#' plan <- plan_mosaics("D:/bouamir/1_flights", "D:/bouamir/2_mosaics", chunk_size = 8)
#' plan                       # chunks, dates, images, period
#' generate_mosaics(plan)
#' }
plan_mosaics <- function(flights_dir, out_dir, chunk_size = 10L, split_drones = TRUE,
                         order = c("random", "chronological"), seed = 1L, overwrite = FALSE, settings = NULL) {
   order <- match.arg(order)
   if (missing(chunk_size) && !is.null(settings)) {
      cs <- if (inherits(settings, "canobs_settings")) settings$settings$chunk_size else settings$chunk_size
      if (!is.null(cs)) chunk_size <- cs
   }
   if (!dir.exists(flights_dir)) stop("Folder not found: ", flights_dir, " (the folder that contains one subfolder ",
                                      "per flight, e.g. RGB_20250101)", call. = FALSE)
   flights_dir <- normalizePath(flights_dir, winslash = "/", mustWork = TRUE)
   dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
   f_plan <- file.path(out_dir, "plan.csv")
   fl <- .flights_table(flights_dir)

   ign <- fl$folder[is.na(fl$epoch)]
   if (length(ign)) message("Ignored (no date in the name, or reserved name): ", paste(ign, collapse = ", "))
   empty <- fl$folder[!is.na(fl$epoch) & fl$n_images == 0]
   if (length(empty)) warning("Folders without images, ignored: ", paste(empty, collapse = ", "), call. = FALSE)
   fl <- fl[!is.na(fl$epoch) & fl$n_images > 0, ]
   if (!nrow(fl)) stop("No flight folder with images in ", flights_dir, call. = FALSE)

   fl$path <- file.path(flights_dir, fl$folder)
   old <- extra <- NULL
   if (file.exists(f_plan) && !overwrite) {
      old <- utils::read.csv(f_plan, colClasses = "character")
      if (!"flights_dir" %in% names(old)) old$flights_dir <- flights_dir
      if (!"path" %in% names(old)) old$path <- NA_character_
      if (!"epoch" %in% names(old)) old$epoch <- NA_character_
      no_path <- is.na(old$path) | !nzchar(old$path)
      old$path[no_path] <- file.path(old$flights_dir[no_path], old$folder[no_path])
      old$path <- normalizePath(old$path, winslash = "/", mustWork = FALSE)
      here <- old$path %in% fl$path
      # rows added by hand with the path of a folder elsewhere: kept as they are
      extra <- old[!here & dir.exists(old$path), , drop = FALSE]
      gone <- old$path[!here & !dir.exists(old$path)]
      if (length(gone)) warning("In plan.csv but not found: ", paste(gone, collapse = ", "), call. = FALSE)
      old <- old[here, , drop = FALSE]
   }
   fl$chunk <- if (is.null(old)) NA_character_ else old$chunk[match(fl$path, old$path)]
   if (!is.null(old)) {                 # epochs edited in the plan are kept
      e_old <- old$epoch[match(fl$path, old$path)]
      keep <- !is.na(e_old) & nzchar(e_old)
      fl$epoch[keep] <- e_old[keep]
   }
   if (!is.null(extra) && nrow(extra)) {
      ex <- .folders_info(extra$path)
      ex$epoch <- ifelse(!is.na(extra$epoch) & nzchar(extra$epoch), extra$epoch, ex$epoch)
      ex$chunk <- extra$chunk
      ex$date <- NA_character_; ex$drone <- ""
      fl <- rbind(fl[, c("folder", "epoch", "n_images", "path", "chunk")], ex[, c("folder", "epoch", "n_images", "path", "chunk")])
   }
   .check_epochs(fl$epoch, fl$folder)
   fl$date <- .date_of_epoch(fl$epoch); fl$drone <- .drone_of_epoch(fl$epoch)
   # a folder of an epoch already planned joins its chunk
   for (i in which(is.na(fl$chunk))) {
      same <- fl$chunk[fl$epoch == fl$epoch[i] & !is.na(fl$chunk)]
      if (length(same)) fl$chunk[i] <- same[1]
   }

   new <- unique(fl$epoch[is.na(fl$chunk)])
   if (length(new)) {
      ep <- unique(fl[fl$epoch %in% new, c("epoch", "date", "drone")])
      groups <- if (split_drones) split(ep, ep$drone) else list(all = ep)
      used <- suppressWarnings(as.integer(sub("^chunk_", "", stats::na.omit(fl$chunk))))
      next_id <- if (length(used) && any(!is.na(used))) max(used, na.rm = TRUE) + 1L else 1L
      if (!split_drones && length(unique(ep$drone)) > 1)
         warning("split_drones = FALSE: chunks can mix drones (", paste(.drone_label(unique(ep$drone)), collapse = ", "),
                 "). Their colours and cameras differ: the colour calibration and the matching of the block may be ",
                 "worse than with one drone per chunk.", call. = FALSE, immediate. = TRUE)
      if (order == "random") set.seed(seed)
      for (g in groups) {
         e <- if (order == "random") g$epoch[sample.int(nrow(g))] else g$epoch[base::order(g$date, g$epoch)]
         parts <- .split_even(e, chunk_size, consecutive = order == "chronological")
         for (p in parts) {
            fl$chunk[fl$epoch %in% p] <- sprintf("chunk_%03d", next_id)
            next_id <- next_id + 1L
         }
      }
   }
   fl$flights_dir <- dirname(fl$path)
   plan <- fl[base::order(fl$chunk, fl$date, fl$epoch), c("chunk", "epoch", "date", "drone", "folder", "n_images",
                                                          "flights_dir", "path")]
   rownames(plan) <- NULL
   utils::write.csv(plan, f_plan, row.names = FALSE)

   ch <- split(plan, plan$chunk)
   message(length(unique(plan$epoch)), " dates (", sum(plan$n_images), " images) in ", length(ch), " chunks",
           if (length(new) && !is.null(old)) paste0(" (", length(new), " new dates)"), "; plan: ", f_plan)
   for (d in unique(plan$drone)) {
      sub <- plan[plan$drone == d, ]
      message("  ", .drone_label(d), ": ", length(unique(sub$epoch)), " dates, ", sum(sub$n_images), " images, ",
              length(unique(sub$chunk)), " chunk(s)")
   }
   sizes <- vapply(ch, function(x) length(unique(x$epoch)), 0L)
   message("  dates per chunk: ", paste(range(sizes), collapse = " to "))
   .new_plan(plan, normalizePath(out_dir, winslash = "/"))
}

.new_plan <- function(plan, out_dir) {
   rownames(plan) <- NULL
   structure(plan, class = c("canobs_plan", "data.frame"), out_dir = out_dir)
}

#' @export
print.canobs_plan <- function(x, ...) {
   p <- as.data.frame(x)
   s <- do.call(rbind, lapply(split(p, factor(p$chunk, unique(p$chunk))), function(g) data.frame(
      chunk = g$chunk[1], drone = paste(unique(.drone_label(g$drone)), collapse = "+"), dates = length(unique(g$epoch)),
      images = sum(as.numeric(g$n_images)), first = min(g$date), last = max(g$date), stringsAsFactors = FALSE)))
   cat("Plan of ", length(unique(p$epoch)), " dates (", sum(as.numeric(p$n_images)), " images) in ", nrow(s),
       " chunks", if (!is.null(attr(x, "out_dir"))) paste0(" -> ", attr(x, "out_dir")), "\n", sep = "")
   print(s, row.names = FALSE)
   cat("(one row per flight folder: as.data.frame(plan); file: plan.csv)\n")
   invisible(x)
}

# A plan given to generate_mosaics(): the result of plan_mosaics(), a data.frame, the path of a CSV file, or (as in
# the versions before 1.0) a folder of flights, planned with plan_mosaics(). Checked and completed; out_dir found.
.as_plan <- function(plan, out_dir, flights_dir, opt) {
   if (is.character(plan) && length(plan) == 1 && dir.exists(plan)) {
      if (is.null(out_dir)) stop("out_dir is needed with a folder of flights.", call. = FALSE)
      message("plan: plan_mosaics() on ", plan)
      return(plan_mosaics(plan, out_dir, chunk_size = opt$chunk_size, split_drones = opt$split_drones,
                          order = opt$order, seed = opt$seed))
   }
   if (is.character(plan) && length(plan) == 1) {
      if (!file.exists(plan)) stop("Plan not found: ", plan, call. = FALSE)
      if (is.null(out_dir)) out_dir <- dirname(normalizePath(plan, winslash = "/"))
      plan <- utils::read.csv(plan, colClasses = "character", check.names = FALSE)
   }
   if (!is.data.frame(plan)) stop("plan: the result of plan_mosaics(), a data.frame or a CSV file.", call. = FALSE)
   if (is.null(out_dir)) out_dir <- attr(plan, "out_dir")
   if (is.null(out_dir)) stop("out_dir is needed (folder of the results).", call. = FALSE)
   p <- as.data.frame(plan, stringsAsFactors = FALSE)
   for (v in c("chunk", "epoch", "folder", "path", "flights_dir"))
      p[[v]] <- if (v %in% names(p)) trimws(as.character(p[[v]])) else rep(NA_character_, nrow(p))
   if (!any(!is.na(p$chunk))) stop("The plan needs the column chunk, and path (full path of each flight folder) or ",
                                    "folder (name of the flight folder, in flights_dir).", call. = FALSE)
   p <- p[nzchar(p$chunk) & !is.na(p$chunk), , drop = FALSE]
   if (!nrow(p)) stop("The plan has no row with a chunk.", call. = FALSE)
   # each flight folder: its full path (column path), or its name (folder) in flights_dir
   has_path <- !is.na(p$path) & nzchar(p$path)
   no_fd <- !has_path & (is.na(p$flights_dir) | !nzchar(p$flights_dir))
   if (any(no_fd)) {
      if (is.null(flights_dir)) stop("Rows of the plan without path nor flights_dir: give flights_dir = (folder of the ",
                                     "flight folders), or the full path of each flight folder in a column path.", call. = FALSE)
      p$flights_dir[no_fd] <- flights_dir
   }
   if (any(!has_path & (is.na(p$folder) | !nzchar(p$folder))))
      stop("Rows of the plan without path nor folder.", call. = FALSE)
   p$path[!has_path] <- file.path(p$flights_dir[!has_path], p$folder[!has_path])
   p$path <- normalizePath(p$path, winslash = "/", mustWork = FALSE)
   p$flights_dir <- dirname(p$path); p$folder <- basename(p$path)
   gone <- !dir.exists(p$path)
   if (any(gone)) stop("Flight folder(s) of the plan not found: ", paste(utils::head(p$path[gone], 5), collapse = ", "),
                       call. = FALSE)
   if (any(duplicated(p$path))) stop("Flight folder(s) twice in the plan: ",
                                     paste(unique(p$path[duplicated(p$path)]), collapse = ", "), call. = FALSE)
   # epoch: the name of the mosaic of the folder. By default the date (and drone) of the folder name; a value in the
   # column epoch of the plan replaces it (e.g. two folders of a flight finished the next day: one mosaic)
   info <- .folders_info(p$path)
   given <- !is.na(p$epoch) & nzchar(p$epoch)
   bad <- !given & is.na(info$epoch)
   if (any(bad)) stop("No date (YYYYMMDD) in the name of the flight folder(s): ", paste(p$path[bad], collapse = ", "),
                      ": rename them, or give their epoch in the column epoch of the plan.", call. = FALSE)
   p$epoch[!given] <- info$epoch[!given]
   .check_epochs(p$epoch, p$folder)
   edited <- given & (is.na(info$epoch) | p$epoch != info$epoch)
   if (any(edited)) message("epoch given by the plan, not the date of the folder name: ",
                            paste0(p$folder[edited], " -> ", p$epoch[edited], collapse = ", "))
   two <- tapply(p$chunk, p$epoch, function(x) length(unique(x)))
   if (any(two > 1)) stop("The folders of an epoch make one mosaic and must be in the same chunk: ",
                          paste(vapply(names(two)[two > 1], function(e) paste0(e, " (", paste(unique(p$chunk[p$epoch == e]),
                                collapse = ", "), ")"), ""), collapse = ", "), call. = FALSE)
   p$date <- .date_of_epoch(p$epoch); p$drone <- .drone_of_epoch(p$epoch); p$n_images <- as.integer(info$n_images)
   if (any(p$n_images == 0)) stop("Flight folder(s) without images: ", paste(p$folder[p$n_images == 0], collapse = ", "),
                                  call. = FALSE)
   drones <- tapply(p$drone, p$chunk, function(x) length(unique(x)))
   if (any(drones > 1)) warning("Chunk(s) with several drones: ", paste(names(drones)[drones > 1], collapse = ", "),
                                call. = FALSE, immediate. = TRUE)
   p <- p[, unique(c("chunk", "epoch", "date", "drone", "folder", "n_images", "flights_dir", "path", names(p)))]
   out_dir <- normalizePath(out_dir, winslash = "/", mustWork = FALSE)
   dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
   f_plan <- file.path(out_dir, "plan.csv")
   old <- if (file.exists(f_plan)) utils::read.csv(f_plan, colClasses = "character") else NULL
   if (is.null(old) || is.null(old$path) ||
       !identical(paste(old$chunk, old$epoch, old$path), paste(p$chunk, p$epoch, p$path))) {
      utils::write.csv(p, f_plan, row.names = FALSE)
      if (!is.null(old)) message("plan.csv updated with the plan given")
   }
   .new_plan(p, out_dir)
}

# ---- generate_mosaics -----------------------------------------------------------------------------------

.mosaic_options <- list(
   # plan
   chunk_size = 10L, split_drones = TRUE, order = "random", seed = 1L,
   # chunks to run, errors, files
   chunks = NULL, on_error = "continue", keep_projects = FALSE, project_dir = NULL, stage_dir = NULL,
   site_name = "", overwrite = FALSE,
   # photogrammetry
   keypoint_limit = NULL, tiepoint_limit = 10000L, calibrate_col = TRUE, calibrate_col_by = "chunk",
   calibrate_vignetting = TRUE, from_mesh = FALSE, downscale_factor_alignement = 1L, downscale_factor_depth_map = 2L,
   data_type = "RGB", sun_sensor = FALSE, check_dates = TRUE,
   odm_path = NULL, odm_runner = "auto", odm_args = NULL, odm_gpu_fix = TRUE,
   # resources
   max_memory_gb = "auto", monitor = FALSE, parallel_epochs = "auto", sfm_cores = "auto")

.check_options <- function(dots) {
   bad <- setdiff(names(dots), names(.mosaic_options))
   if (length(bad) || any(!nzchar(names(dots))))
      stop("Unknown option(s): ", paste(bad, collapse = ", "), ". Options: ",
           paste(names(.mosaic_options), collapse = ", "), " (see ?generate_mosaics).", call. = FALSE)
   utils::modifyList(.mosaic_options, dots, keep.null = TRUE)
}

.bar <- function(done, total, width = 30) {
   k <- if (total > 0) round(width * done / total) else 0
   paste0("[", strrep("#", k), strrep("-", width - k), "] ", done, "/", total)
}

.fmt_min <- function(m) if (is.na(m)) "?" else if (m < 90) sprintf("%.0f min", m) else sprintf("%.1f h", m / 60)

.read_journal <- function(f) {
   if (!file.exists(f)) return(data.frame(chunk = character(0), epoch = character(0), status = character(0),
                                          started = character(0), minutes = numeric(0), file = character(0),
                                          message = character(0), versions = character(0), stringsAsFactors = FALSE))
   jr <- utils::read.csv(f, colClasses = c(minutes = "numeric"), stringsAsFactors = FALSE)
   if (!"versions" %in% names(jr)) jr$versions <- rep(NA_character_, nrow(jr))    # journals of canobsR < 1.0
   jr
}

#' Orthomosaics of a long series of drone flights
#'
#' @description
#' Makes one orthomosaic per date (and drone) for all the flights of a plan, with the Time-SIFT method, chunk of
#' dates by chunk of dates, with OpenDroneMap (default) or Agisoft Metashape. The plan (the chunks of dates) is made
#' first by [plan_mosaics()], and can be looked at and edited before:
#'
#' ```
#' plan <- plan_mosaics(flights_dir, out_dir)
#' generate_mosaics(plan)
#' ```
#'
#' Designed for long series (100 dates and more, hundreds of hectares at 5 cm) on a single computer:
#' * **resume**: each mosaic is recorded in `out_dir/journal.csv` as soon as it is made. Run the same command again
#'   after an interruption (crash, power cut, Esc): the mosaics already made are skipped, and an interrupted chunk
#'   restarts from its last finished step;
#' * **errors**: by default, a chunk that fails is recorded with its error and the next chunk starts
#'   (`on_error = "stop"` stops). Run the command again to retry the failed chunks only;
#' * **new flights**: add the new flight folders, run [plan_mosaics()] again (the chunks already planned are kept,
#'   the new dates make new chunks), then `generate_mosaics()`;
#' * **progress and report**: progress of the chunks with an estimated remaining time; a report at the end; the full
#'   output of each chunk in `out_dir/logs/`;
#' * **disk space**: the images are not copied. ODM needs them in its project folder: they are hard-linked there
#'   (no disk space used) if the project folder is on the same disk as the images, otherwise copied, one chunk at a
#'   time. Each project is deleted once its mosaics are made (option `keep_projects`).
#'
#' Output folder: `orthomosaics/` (one GeoTIFF per epoch, e.g. `20250101.tif`, `20250115_Matrice4E.tif`),
#' `dem/` (if `keep_dem`), `plan.csv`, `journal.csv`, `settings.json`, `logs/`, `projects/` (during processing).
#'
#' @param plan the plan of the chunks: the result of [plan_mosaics()] (or a data.frame edited from it), or the path
#'   of a plan in CSV (see the section Plan made or edited by hand of [plan_mosaics()]). A folder of flights is
#'   also accepted: it is then planned by [plan_mosaics()] with the options of the plan below.
#' @param out_dir character. Output folder of the series. Default: the one of the plan (`plan_mosaics()`), or the
#'   folder of the CSV file.
#' @param flights_dir character. Folder of the flight folders, for a plan without the column `flights_dir`.
#' @param engine character. `"odm"` (OpenDroneMap, default) or `"metashape"` (licence needed).
#' @param resolution numeric. Pixel size of the mosaics, in metres.
#' @param crs character. Coordinate reference system of the mosaics, e.g. `"EPSG:32633"`. `"auto"` (default): the
#'   WGS 84 / UTM zone of the site, from the GPS positions of the images.
#' @param keep_dem logical. Also saves the elevation models (DSM), in `out_dir/dem` (ODM: computing time + 10-20 %).
#' @param tmp_dir character. Folder for the temporary files (tens of GB for large sites): on a disk with space.
#'   Default: `out_dir/_tmp`.
#' @param settings the result of [suggest_settings()] (or a list of options): its settings are used for the
#'   arguments and options not given in the call.
#' @param n_cores Threads of ODM: an integer, or `"auto"` (default): the processors minus a few left free for the
#'   computer, within the free memory: the SfM of a chunk needs about 1.4 GB per thread (feature detection) and uses
#'   at most 16 threads (more slow down its matching), the processing of each date much less memory (e.g. laptop
#'   with 28 processors and 18 GB free: 11 and 25 threads). The choices are printed. Metashape
#'   manages its processors itself.
#' @param ... Advanced options, by name (an unknown name is an error); all have a default value, listed in the
#'   sections below: plan of the chunks, run, photogrammetry, resources.
#'
#' @section Options of the plan:
#' Only used when `plan` is a folder of flights (see [plan_mosaics()]):
#' * `chunk_size` (10): largest number of dates per chunk; the chunks of a drone have even sizes;
#' * `split_drones` (TRUE): one drone per chunk (drone = end of the folder name);
#' * `order` ("random"): `"random"` spreads the dates of each chunk over the whole series, `"chronological"` makes
#'   chunks of consecutive dates;
#' * `seed` (1): seed of the random order (the same plan for the same seed).
#'
#' @section Options of the run:
#' * `chunks` (NULL: all): ids of the chunks to process, e.g. `c("chunk_001", "chunk_002")`;
#' * `on_error` ("continue"): a failed chunk is recorded and the next one starts; `"stop"` stops;
#' * `keep_projects` (FALSE): keeps the photogrammetric projects (otherwise each date is emptied as soon as its
#'   mosaic is made, and the project deleted at the end of the chunk);
#' * `project_dir` (`out_dir/projects`): folder of the photogrammetric projects; on the disk of the images, they are
#'   hard-linked instead of copied;
#' * `stage_dir` (NULL): local folder where the images of each chunk are copied (image files only) and processed,
#'   then deleted when the chunk is done: for images on a network drive;
#' * `site_name` (""): prefix of the file names, e.g. `"MBALMAYO"` gives `MBALMAYO_20250115.tif`;
#' * `overwrite` (FALSE): TRUE makes again the mosaics already made.
#'
#' @section Photogrammetry options:
#' The two engines are set to do the same processing as far as possible (same images and dates, same number of
#' keypoints, depth maps at the same image resolution, colour calibration on the same tie points); the remaining
#' differences come from the software (see `system.file("ENGINES.md", package = "canobsR")`, in French).
#' * `downscale_factor_depth_map` (2): size of the depth maps: 1 (images at full size), 2 (half size: Metashape
#'   "High", ODM "ultra"), 4 (quarter: 2 to 3 times faster, 4 times less memory, less detail in the 3D surface),
#'   8, 16;
#' * `downscale_factor_alignement` (1): size of the images for the alignment (keypoints): 0 (highest), 1 (full size),
#'   2, 4, 8;
#' * `keypoint_limit` (NULL: 10000 for ODM, 100000 for Metashape): keypoints per image for the alignment. On the test
#'   data, the co-registration between dates was the same with 10000 or 100000 keypoints (2.2-2.3 cm);
#' * `tiepoint_limit` (10000): Metashape only, tie points kept per image;
#' * `calibrate_col` (TRUE): one gain per image and colour channel so that the tie points have the same colour in
#'   all the images where they are seen (brightness and white balance), see `color_gains.csv`;
#' * `calibrate_col_by` ("chunk"): `"chunk"`: all the images of all the dates together (colours harmonised inside
#'   and between the mosaics; part of the real changes between dates can be reduced); `"date"`: the images of each
#'   date together (the colour level of each date is kept);
#' * `calibrate_vignetting` (TRUE): ODM, with `calibrate_col`: also corrects the vignetting, per camera;
#' * `from_mesh` (FALSE): orthomosaics projected on the mesh instead of the elevation model (ODM: full 3D mesh);
#' * `data_type` ("RGB"), `sun_sensor` (FALSE): Metashape only, `"MS"` for multispectral images and calibration with
#'   the sun sensor;
#' * `check_dates` (TRUE): reports the folders whose images were taken on another day than the folder date
#'   (information only);
#' * `odm_path` (NULL): ODM launcher (`run.bat` on Windows, `run.sh` on Linux), image name with docker, image file
#'   with apptainer. Default: found by [canobs_setup()];
#' * `odm_runner` ("auto": the ODM installed, else docker, else apptainer): `"native"`, `"docker"` (image
#'   `opendronemap/odm`, or `opendronemap/odm:gpu` with an NVIDIA GPU) or `"apptainer"` (clusters: `odm_path` = the
#'   `.sif` image);
#' * `odm_args` (NULL): other options passed to ODM, e.g. `c("--matcher-neighbors", "16")`;
#' * `odm_gpu_fix` (TRUE): Windows, renames the dummy `nvcuda.dll` of the ODM installer that hides the NVIDIA GPU.
#'
#' @section Options for the resources:
#' * `max_memory_gb` ("auto": 75 % of the RAM, within the free memory): memory ODM may use, for the automatic choices;
#' * `parallel_epochs` ("auto"): dates of a chunk processed at the same time after its SfM, each with a share of the
#'   threads: as many as the free memory allows (about 3 GB + 0.27 GB per image of the largest date, depth maps at
#'   half size), at most one per 8 processors, one per 1.5 GB of GPU memory, and as the free disk allows;
#' * `sfm_cores` ("auto"): threads of the SfM block, at most 16 (the matching of OpenSfM slows down beyond: on a
#'   64-thread server, 18.9 min with 50 threads, 2.8 min with 16); an integer can only lower it;
#' * `monitor` (FALSE): TRUE records the use of the processors, RAM, GPU and disk every 5 s in
#'   `logs/resources_<chunk>.csv`, and prints a table per step of ODM.
#'
#' @section ODM:
#' * only RGB images are handled for now;
#' * the folder defines the date: all the images of a folder make one mosaic, even if some were taken on another
#'   day (see [check_flights()]); an error is raised if the same image file is found twice;
#' * after the SfM of the chunk, each date is processed in its own ODM project (dense matching, mesh, texture,
#'   orthophoto), checked to contain only the images of its date (see [check_odm_epochs()]);
#' * when the depth maps of a date do not fit in memory to be fused at once, ODM fuses them by parts (same depth maps,
#'   slower); a larger Windows page file avoids it;
#' * the orthomosaics have the format of Metashape: 3 bands (RGB), white (255) background, pixel size `resolution`,
#'   coordinate system `crs`;
#' * a summary is printed after each chunk (cameras, images aligned per date, parts of the SfM block, colours, time
#'   per date), from `logs/report_<chunk>.json`.
#'
#' The Time-SIFT method: Feurer D., Vinatier F. (2018), ISPRS Journal of Photogrammetry and Remote Sensing 146,
#' 495-506, \doi{10.1016/j.isprsjprs.2018.10.016}.
#' @return Invisibly, the journal (data.frame, one row per epoch: `chunk`, `epoch`, `status`, `started`, `minutes`,
#'   `file`, `message`).
#' @export
#' @examples
#' \dontrun{
#' plan <- plan_mosaics("D:/bouamir/1_flights", "D:/bouamir/2_mosaics")
#' plan                                   # look at the chunks (edit them if needed)
#' generate_mosaics(plan)
#' # after an interruption: the same command; after new flights: plan_mosaics() again, then generate_mosaics()
#' # a plan edited in a spreadsheet
#' generate_mosaics("D:/bouamir/2_mosaics/plan.csv")
#' # advanced options
#' generate_mosaics(plan, keep_dem = TRUE, tmp_dir = "E:/tmp", keypoint_limit = 20000)
#' }
generate_mosaics <- function(plan, out_dir = NULL, engine = c("odm", "metashape"), resolution = 0.05,
                             crs = "auto", keep_dem = FALSE, tmp_dir = NULL, n_cores = "auto", settings = NULL,
                             flights_dir = NULL, ...) {
   engine <- match.arg(engine)
   dots <- list(...)
   if (missing(plan) && !is.null(flights_dir)) plan <- flights_dir      # generate_mosaics(flights_dir = ) of 0.9
   if (!is.null(settings)) {                         # suggest_settings(): used for what is not given here
      if (!inherits(settings, "canobs_settings") && !is.list(settings))
         stop("settings: the result of suggest_settings() (or a list of options).", call. = FALSE)
      s <- if (inherits(settings, "canobs_settings")) settings$settings else settings
      for (nm in intersect(names(s), names(.mosaic_options))) if (is.null(dots[[nm]]) && !is.null(s[[nm]])) dots[[nm]] <- s[[nm]]
      if (missing(tmp_dir) && !is.null(s$tmp_dir)) tmp_dir <- s$tmp_dir
      if (missing(n_cores) && !is.null(s$n_cores)) n_cores <- s$n_cores
      message("settings: ", paste(names(dots), vapply(dots, function(v) paste(format(v), collapse = ","), ""),
                                  sep = " = ", collapse = ", "))
   }
   opt <- .check_options(dots)
   opt$on_error <- match.arg(opt$on_error, c("continue", "stop"))
   if (is.null(canobs_config())) stop("Run canobsR::canobs_setup() first.", call. = FALSE)
   plan <- .as_plan(plan, out_dir, flights_dir, opt)
   out_dir <- attr(plan, "out_dir")
   plan <- as.data.frame(plan)
   flights_dir <- unique(plan$flights_dir)
   d_ortho <- file.path(out_dir, "orthomosaics"); d_dem <- file.path(out_dir, "dem"); d_log <- file.path(out_dir, "logs")
   cfg0 <- canobs_config()                  # last run: canobs_check_odm_gpu() reads its logs without argument
   if (!is.null(cfg0)) {
      cfg0$last_out_dir <- normalizePath(out_dir, winslash = "/", mustWork = FALSE)
      try(saveRDS(cfg0, .canobs_config_file()), silent = TRUE)
   }
   d_proj <- if (is.null(opt$project_dir)) file.path(out_dir, "projects") else opt$project_dir
   if (is.null(tmp_dir)) tmp_dir <- file.path(out_dir, "_tmp")
   for (d in c(d_ortho, d_log, d_proj, tmp_dir, if (keep_dem) d_dem)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
   f_journal <- file.path(out_dir, "journal.csv"); f_set <- file.path(out_dir, "settings.json")
   t_start <- Sys.time()
   rule <- strrep("=", 100)
   message(rule, "\ngenerate_mosaics(): ", length(unique(plan$epoch)), " dates in ", length(unique(plan$chunk)),
           " chunks (", if (length(flights_dir) > 3) paste(length(flights_dir), "folders of flights") else
              paste(flights_dir, collapse = ", "), ")\n  -> ", out_dir, "\n", rule)
   .check_reinstalled()
   .check_free_space(c(out_dir = out_dir, tmp_dir = tmp_dir, projects = d_proj))
   .check_places(flights_dir, out_dir, d_proj, tmp_dir, opt$stage_dir)

   # settings: the crs is decided once for the whole series; a change of settings is reported
   set <- if (file.exists(f_set)) jsonlite::read_json(f_set, simplifyVector = TRUE) else NULL
   if (identical(crs, "auto")) crs <- if (!is.null(set$crs)) set$crs else sub("::", ":", .auto_crs(dirname(plan$path[1]), as.list(unique(plan$path))), fixed = TRUE)
   new_set <- list(engine = engine, resolution = resolution, crs = sub("::", ":", crs, fixed = TRUE), keep_dem = keep_dem,
                   keypoint_limit = opt$keypoint_limit, calibrate_col = opt$calibrate_col,
                   calibrate_col_by = opt$calibrate_col_by, calibrate_vignetting = opt$calibrate_vignetting,
                   from_mesh = opt$from_mesh, canobsR = as.character(utils::packageVersion("canobsR")))
   if (!is.null(set)) {
      ch <- names(new_set)[!mapply(identical, lapply(new_set, as.character), lapply(set[names(new_set)], as.character))]
      ch <- setdiff(ch, "canobsR")
      if (length(ch)) warning("Settings changed since the first run (", paste(ch, collapse = ", "), "): the mosaics ",
                              "already made keep the previous ones (overwrite = TRUE to make them again).",
                              call. = FALSE, immediate. = TRUE)
   }
   jsonlite::write_json(new_set, f_set, auto_unbox = TRUE, pretty = TRUE, null = "null")
   message("engine ", engine, ", ", resolution, " m, ", new_set$crs, if (keep_dem) ", with DSM")

   # journal
   jr <- .read_journal(f_journal)
   ep <- unique(plan[, c("chunk", "epoch")])
   ep$file <- file.path(d_ortho, paste0(if (nzchar(opt$site_name)) paste0(opt$site_name, "_"), ep$epoch, ".tif"))
   is_done <- function(e) {
      j <- jr[jr$epoch == e & jr$status == "done", ]
      nrow(j) > 0 && file.exists(j$file[nrow(j)])
   }
   ep$done <- !opt$overwrite & vapply(ep$epoch, is_done, TRUE)
   chunks <- unique(ep$chunk)
   if (!is.null(opt$chunks)) chunks <- intersect(chunks, opt$chunks)
   todo <- chunks[vapply(chunks, function(k) any(!ep$done[ep$chunk == k]), TRUE)]
   message(sum(ep$done), "/", nrow(ep), " mosaics already made; ", length(todo), " chunk(s) to process")

   # provenance: versions in the journal and in the metadata of the mosaics (CANOBS_MOSAIC_*)
   eng_txt <- if (engine == "odm") {
      o <- tryCatch(.find_odm(if (is.null(opt$odm_path)) canobs_config()$odm_path else opt$odm_path), error = function(e) NULL)
      if (is.null(o)) "ODM (container)" else paste("ODM", .odm_version(o))
   } else paste("Metashape", canobs_config()$versions$metashape %||% "?")
   versions_txt <- paste0("canobsR ", .provenance()$canobsR, "; ", eng_txt)
   message("versions: ", versions_txt)
   n_img <- tapply(plan$n_images, plan$chunk, sum)
   t_img <- NA_real_                                        # minutes per image, from the chunks of this run
   for (i in seq_along(todo)) {
      k <- todo[i]
      rows <- plan[plan$chunk == k, ]
      left <- sum(n_img[todo[i:length(todo)]])
      message("\n", rule, "\n", .bar(i - 1, length(todo)), " chunks   ", k, ": ", length(unique(rows$epoch)), " dates, ",
              sum(rows$n_images), " images (", paste(unique(.drone_label(rows$drone)), collapse = ", "), ")",
              "   remaining time: ", .fmt_min(t_img * left), "\n", rule)
      log <- file.path(d_log, paste0(k, ".log"))
      cat(format(Sys.time()), k, "\n", file = log, append = TRUE)
      old <- options(canobsR.call_log = log)
      t0 <- Sys.time()
      paths <- unique(rows$path)
      src <- dirname(paths[1]); proj <- file.path(d_proj, k); folders <- paths
      if (!is.null(opt$stage_dir)) {
         dir.create(opt$stage_dir, recursive = TRUE, showWarnings = FALSE)
         stage <- normalizePath(opt$stage_dir, winslash = "/", mustWork = FALSE)
         src <- file.path(stage, "flights"); proj <- file.path(opt$stage_dir, "projects", k)
         folders <- .staged_names(paths, src)          # full paths: the epochs below are given for them
      }
      # epoch of each folder, decided by the plan
      epochs_of <- stats::setNames(as.list(rows$epoch[match(paths, rows$path)]), folders)
      # disk: the chunk must fit (images copied, SfM block, dates processed at the same time)
      need <- .chunk_disk_gb(rows, staged = !is.null(opt$stage_dir), depth = opt$downscale_factor_depth_map)
      free <- .free_gb(proj)
      resumed <- dir.exists(file.path(proj, "timesift_block"))
      if (resumed)    # what the chunk already uses is on the disk: each date checks its own need, after the cleaning
         message("disk: ", k, " resumed (its SfM block is there), ", round(free), " GB free (", dirname(proj), "); ",
                 "the block is cleaned of the dates already done, then each date checks the disk before it starts")
      else if (!is.na(free) && free < need)
         stop("Not enough free disk for ", k, ": about ", round(need), " GB needed (", sum(rows$n_images), " images), ",
              round(free), " GB free on the disk of ", proj, ". Free some space (or choose a project_dir / stage_dir ",
              "on another disk, a smaller chunk_size), then run the same command again.", call. = FALSE)
      if (!resumed)
         message("disk: about ", round(need), " GB needed for ", k, " at most, ", round(free), " GB free (", dirname(proj), ")")
      err <- tryCatch({
         if (!is.null(opt$stage_dir)) .stage_images(paths, folders)
         .timesift_chunk(path_in = src, out_dir_ortho = d_ortho, out_dir_DEM = if (keep_dem) d_dem else NULL,
                       out_dir_project = proj, data_type = opt$data_type, resol_ref = resolution, crs = crs,
                       site_name = opt$site_name, calibrate_col = opt$calibrate_col, sun_sensor = opt$sun_sensor,
                       from_mesh = opt$from_mesh, downscale_factor_alignement = opt$downscale_factor_alignement,
                       downscale_factor_depth_map = opt$downscale_factor_depth_map, folder_names = folders,
                       epochs_of = epochs_of,
                       calibrate_col_by = opt$calibrate_col_by, engine = engine, odm_path = opt$odm_path,
                       odm_runner = opt$odm_runner, odm_args = opt$odm_args, overwrite = opt$overwrite,
                       check_dates = opt$check_dates, tempdir_custom = tmp_dir, keypoint_limit = opt$keypoint_limit,
                       tiepoint_limit = opt$tiepoint_limit, calibrate_vignetting = opt$calibrate_vignetting,
                       odm_gpu_fix = opt$odm_gpu_fix, n_cores = n_cores, max_memory_gb = opt$max_memory_gb,
                       monitor_file = if (isTRUE(opt$monitor)) file.path(d_log, paste0("resources_", k, ".csv")),
                       parallel_epochs = opt$parallel_epochs, sfm_cores = opt$sfm_cores,
                       clean_epochs = !opt$keep_projects,
                       report_file = file.path(d_log, paste0("report_", k, ".json")))
         NULL
      }, error = function(e) conditionMessage(e), interrupt = function(e) "interrupted")
      options(old)
      mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
      e_k <- ep[ep$chunk == k, ]
      ok <- file.exists(e_k$file)
      jr <- jr[!jr$epoch %in% e_k$epoch, ]
      jr <- rbind(jr, data.frame(chunk = k, epoch = e_k$epoch, status = ifelse(ok, "done", "failed"),
                                 started = format(t0), minutes = round(mins, 1), file = e_k$file,
                                 message = if (is.null(err)) ifelse(ok, "", "mosaic not produced") else gsub("[\r\n]+", " ", err),
                                 versions = versions_txt, stringsAsFactors = FALSE))
      utils::write.csv(jr, f_journal, row.names = FALSE)
      .stamp_mosaics(e_k[ok, ], rows, if (keep_dem) d_dem, versions_txt,
                     c(new_set, list(downscale_factor_depth_map = opt$downscale_factor_depth_map)))
      .print_chunk_report(file.path(d_log, paste0("report_", k, ".json")), k, made = e_k$epoch[ok])
      # images copied to stage_dir: deleted once the chunk is done (kept if it failed: the project, kept to resume,
      # has hard links to them anyway)
      if (!is.null(opt$stage_dir) && all(ok)) unlink(src, recursive = TRUE)
      if (all(ok)) {
         if (!opt$keep_projects) unlink(proj, recursive = TRUE)
         t_img <- if (is.na(t_img)) mins / sum(rows$n_images) else (t_img + mins / sum(rows$n_images)) / 2
         message("[OK] ", k, ": ", sum(ok), " mosaic(s) in ", .fmt_min(mins))
      } else {
         message("[!!] ", k, ": ", sum(!ok), " mosaic(s) not made: ", if (is.null(err)) "see the log" else err,
                 "\n     log: ", log, "\n     the project is kept: running the command again resumes it")
         if (identical(err, "interrupted")) stop("Interrupted: run the same command again to resume.", call. = FALSE)
         if (opt$on_error == "stop") stop("Chunk ", k, " failed (on_error = \"stop\").", call. = FALSE)
      }
   }

   # report
   jr <- .read_journal(f_journal)
   jr <- jr[jr$epoch %in% ep$epoch, ]
   n_ok <- sum(jr$status == "done"); failed <- jr[jr$status != "done", ]
   message("\n", rule, "\nReport: ", n_ok, "/", nrow(ep), " mosaics made", if (nrow(failed)) paste0(", ", nrow(failed), " failed"),
           " (", .fmt_min(as.numeric(difftime(Sys.time(), t_start, units = "mins"))), " for this run)")
   if (nrow(failed)) {
      for (k in unique(failed$chunk)) message("  [!!] ", k, ": ", paste(failed$epoch[failed$chunk == k], collapse = ", "),
                                               "\n       ", failed$message[failed$chunk == k][1])
      message("  Run the same command again to retry them (the mosaics made are kept).\n",
              "  Known problems and their solutions: ", .doc_url("articles/Known-issues.html"))
   }
   missing <- setdiff(ep$epoch, jr$epoch)
   if (length(missing)) message("  not processed in this run: ", length(missing), " dates (option chunks)")
   message("  mosaics: ", d_ortho, "\n  journal:  ", f_journal, "\n", rule)
   invisible(jr)
}


# Free space (GB) of the disk of a path (NA if unknown)
.free_gb <- function(path) {
   v <- tryCatch(.canobs_call("resources", "disk_free_gb", paths = I(path), .echo = FALSE)[[1]], error = function(e) NULL)
   if (is.null(v)) NA_real_ else as.numeric(v)
}

# Disk needed by a chunk (GB), estimate for 20 Mpx images: images copied to stage_dir (~10 MB each), SfM block of all
# the dates, kept until the end of the chunk (features, matches, undistorted TIFF images: ~55 MB per image), and the
# date(s) being processed (colour-corrected images and point cloud, mesh: ~0.1 GB per image; depth maps: ~0.1 GB per
# image at half the image size, 4 x less at 1/4; each date is emptied once its mosaic is made). At least one date at
# a time; the dates in parallel are limited by the free disk.
.chunk_disk_gb <- function(rows, staged = FALSE, depth = 2) {
   p <- .perf                                   # measured on Mbalmayo, 30/11/2026 (see suggest_settings.R)
   n <- sum(rows$n_images)
   n_epoch <- max(tapply(rows$n_images, rows$epoch, sum))
   n * (p$disk_block + if (staged) p$disk_stage else 0) + (p$disk_epoch + p$disk_dmap * (2 / max(1, depth))^2) * n_epoch + 10
}

# Copies the images (only) of some flight folders to a local folder, keeping the sub-folders; the files already there
# with the same size are not copied again (a chunk resumed after an interruption). Network drives: 3 tries per file.
# Folders where the flight folders `paths` are copied in `dest`: their names (a number added when two have the same)
.staged_names <- function(paths, dest) {
   b <- basename(paths)
   n <- stats::ave(seq_along(b), b, FUN = seq_along)
   file.path(dest, ifelse(n > 1, paste0(b, "_", n), b))
}

# Copy of the images of the flight folders `paths` to the folders `staged` (images already there are not copied again)
# Provenance in the metadata of the mosaics (and elevation models) made: epoch, chunk, flight folders, versions,
# settings (keys CANOBS_MOSAIC_*; terra::describe(file) shows them)
.stamp_mosaics <- function(e_k, rows, d_dem, versions_txt, settings) {
   if (!nrow(e_k)) return(invisible(0))
   entries <- list()
   for (i in seq_len(nrow(e_k))) {
      r <- rows[rows$epoch == e_k$epoch[i], ]
      items <- list(epoch = e_k$epoch[i], chunk = e_k$chunk[i], flight_folders = as.list(r$path),
                    n_images = sum(r$n_images), versions = versions_txt, settings = settings)
      entries[[length(entries) + 1]] <- list(file = e_k$file[i], items = items)
      if (!is.null(d_dem)) entries[[length(entries) + 1]] <- list(file = file.path(d_dem, basename(e_k$file[i])), items = items)
   }
   tryCatch(.canobs_call("provenance", "stamp_many", entries = entries, prefix = "MOSAIC", .echo = FALSE),
            error = function(e) message("(provenance not written in the metadata of the mosaics: ", conditionMessage(e), ")"))
}

.stage_images <- function(paths, staged) {
   t0 <- Sys.time()
   dest <- unique(dirname(staged))[1]
   dir.create(dest, recursive = TRUE, showWarnings = FALSE)
   ext <- "\\.(jpe?g|tiff?|png|dng)$"
   lst <- lapply(paths, function(f) list.files(f, ext, recursive = TRUE, ignore.case = TRUE))
   from <- unlist(Map(file.path, paths, lst), use.names = FALSE)
   to <- unlist(Map(file.path, staged, lst), use.names = FALSE)
   flights_dir <- paste(unique(dirname(paths)), collapse = ", ")
   rel <- from
   size <- file.size(from)
   same <- file.exists(to) & file.size(to) == size
   todo <- is.na(same) | !same
   message("copy of ", sum(todo), " images (", round(sum(size[todo]) / 1e9, 1), " GB) to ", dest,
           if (any(!todo)) paste0(" (", sum(!todo), " already there)"), "...")
   for (d in unique(dirname(to[todo]))) dir.create(d, recursive = TRUE, showWarnings = FALSE)
   for (try in 1:3) {
      i <- which(todo)
      if (!length(i)) break
      if (try > 1) { message("  ", length(i), " images not copied: new try in 30 s"); Sys.sleep(30) }
      file.copy(from[i], to[i], overwrite = TRUE, copy.date = TRUE)
      same <- file.exists(to[i]) & file.size(to[i]) == size[i]
      todo[i] <- is.na(same) | !same
   }
   if (any(todo)) stop(sum(todo), " images could not be copied from ", flights_dir, " (first: ", from[todo][1], ")",
                       call. = FALSE)
   message("  copied in ", .fmt_min(as.numeric(difftime(Sys.time(), t0, units = "mins"))))
   invisible(length(rel))
}

# Free space of the disks where the mosaics, the temporary files and the ODM projects are written: a message, and a
# warning below `min_gb` (an ODM chunk of ~10 dates of 20 Mpx images needs tens of GB while it runs).
.check_free_space <- function(dirs, min_gb = 30) {
   dirs <- dirs[!duplicated(dirs)]
   free <- tryCatch(.canobs_call("resources", "disk_free_gb", paths = I(unname(dirs)), .echo = FALSE),
                    error = function(e) NULL)
   if (is.null(free)) return(invisible(NULL))
   gb <- vapply(unname(dirs), function(d) if (is.null(free[[d]])) NA_real_ else as.numeric(free[[d]]), 0)
   message("free space: ", paste0(names(dirs), " ", gb, " GB", collapse = ", "))
   low <- !is.na(gb) & gb < min_gb
   if (any(low))
      warning("little free space for ", paste0(names(dirs)[low], " (", dirs[low], ": ", gb[low], " GB)", collapse = ", "),
              ": ODM may stop with a full disk. Free some space or choose tmp_dir / out_dir on another disk.",
              call. = FALSE, immediate. = TRUE)
   invisible(gb)
}


# Network drives and system disk: warnings for what made runs slow or fail on test computers
.check_places <- function(flights_dir, out_dir, d_proj, tmp_dir, stage_dir) {
   p <- c(flights = flights_dir[1], projects = if (is.null(stage_dir)) d_proj, tmp_dir = tmp_dir,
          stage_dir = stage_dir, out_dir = out_dir)
   rem <- tryCatch(.canobs_call("resources", "remote_paths", paths = I(unname(p)), .echo = FALSE),
                   error = function(e) NULL)
   is_rem <- function(nm) nm %in% names(p) && isTRUE(rem[[p[[nm]]]])
   if (is_rem("flights") && is.null(stage_dir))
      warning("the flights are on a network drive (", p[["flights"]], "): ODM reads each image several times, which is ",
              "slow there. Give a local folder: generate_mosaics(..., stage_dir = \"D:/canobs_stage\") copies the images ",
              "of each chunk there and deletes them when its mosaics are made.", call. = FALSE, immediate. = TRUE)
   for (nm in intersect(c("projects", "tmp_dir", "stage_dir"), names(p)))
      if (is_rem(nm))
         warning(nm, " is on a network drive (", p[[nm]], "): the ODM projects and temporary files are written and read ",
                 "a lot, which is very slow and can fail there. Choose a local disk (stage_dir, tmp_dir, project_dir).",
                 call. = FALSE, immediate. = TRUE)
   if (is_rem("out_dir") && is.null(stage_dir))
      message("note: out_dir is on a network drive: fine for the mosaics, but give a local stage_dir for the processing.")
   if (.Platform$OS.type == "windows") {
      sd <- paste0(Sys.getenv("SystemDrive", "C:"), "/")
      f <- tryCatch(.canobs_call("resources", "disk_free_gb", paths = I(sd), .echo = FALSE)[[sd]], error = function(e) NULL)
      if (!is.null(f) && as.numeric(f) < 15)
         warning("only ", f, " GB free on the system disk ", sd, ": Windows, R and some programs write their temporary ",
                 "files there and may fail when it is full. Free some space.", call. = FALSE, immediate. = TRUE)
   }
   invisible(rem)
}

# Summary of a chunk processed with ODM (report written by canobspy: cameras, images aligned, parts of the SfM block,
# colour calibration, dates in parallel, time and tiling per date)
# made: epochs of the chunk whose mosaic exists (a date done in an earlier run of the chunk has no status in the
# report of this run)
.print_chunk_report <- function(f, k, made = character(0)) {
   if (!file.exists(f)) return(invisible(NULL))
   r <- tryCatch(jsonlite::read_json(f), error = function(e) NULL)
   if (is.null(r)) return(invisible(NULL))
   ep <- r$epochs
   n_img <- sum(vapply(ep, function(e) as.numeric(e$images), 0))
   n_ali <- sum(vapply(ep, function(e) if (is.null(e$aligned)) NA_real_ else as.numeric(e$aligned), 0))
   say <- function(...) message("  ", ...)
   message("---- summary of ", k, ": ", length(ep), " date(s), ", n_img, " images")
   cams <- r$cameras$all
   if (length(cams)) {
      say("cameras: ", paste0(names(cams), " (", unlist(cams), " images)", collapse = ", "))
      if (length(cams) > 1)
         say("  -> processed together in one SfM block; colour gains computed for all the images together, ",
             "vignetting corrected per camera")
   }
   if (!is.null(r$sfm)) {
      parts <- vapply(r$sfm$parts, function(p) as.numeric(p$images), 0)
      say("SfM block: ", r$sfm$minutes, " min, ", n_ali, " / ", n_img, " images aligned (", round(100 * n_ali / n_img), " %)",
          if (length(parts) > 1) paste0("; in ", length(parts), " parts (", paste(utils::head(parts, 4), collapse = ", "),
                                         if (length(parts) > 4) ", ...", " images): placed relative to each other by GPS"))
   }
   if (!is.null(r$colour))
      say("colours (", r$colour$mode, "): gains from ", r$colour$gain_min, " to ", r$colour$gain_max,
          if (r$colour$images_at_bounds > 0) paste0(" (", r$colour$images_at_bounds, " images at the limit 0.5 or 2: see color_gains.csv)"),
          if (length(r$colour$vignetting_cameras)) paste0("; vignetting for ", length(r$colour$vignetting_cameras), " camera(s)"))
   if (!is.null(r$parallel_epochs)) say("dates processed ", r$parallel_epochs, " at a time (", r$parallel_why, ")")
   tab <- do.call(rbind, lapply(names(ep), function(e) {
      x <- ep[[e]]
      cam <- r$cameras$epochs[[e]]
      data.frame(date = e, images = x$images, aligned = if (is.null(x$aligned)) NA else x$aligned,
                 camera = if (length(cam)) paste(names(cam), collapse = "+") else "",
                 minutes = if (is.null(x$minutes)) NA else x$minutes,
                 tiled = if (is.null(x$tiled)) NA else x$tiled,
                 missing_parts = if (is.null(x$missing_parts)) 0 else
                    paste0(x$missing_parts, "/", if (is.null(x$parts)) "?" else x$parts),
                 status = if (!is.null(x$status)) x$status else if (e %in% made) "done before" else "not done",
                 stringsAsFactors = FALSE)
   }))
   if (length(unique(tab$camera)) < 2) tab$camera <- NULL
   if (!any(tab$tiled %in% TRUE)) tab$tiled <- NULL
   miss <- tab$date[tab$missing_parts != "0"]
   if (!length(miss)) tab$missing_parts <- NULL
   message(paste("   ", utils::capture.output(print(tab, row.names = FALSE)), collapse = "\n"))
   if (length(miss))
      say("[!!] missing_parts: parts of the area that ODM could not reconstruct when it fused the depth maps by parts ",
          "(", paste(miss, collapse = ", "), "): CHECK THESE MOSAICS for a hole or a smeared zone.")
   if ("tiled" %in% names(tab))
      say("tiled = TRUE: the memory was not enough to fuse the depth maps of the date at once; ODM fused them by ",
          "parts (same depth maps, slower). More virtual memory (Windows page file) or RAM avoids it.")
   invisible(r)
}

#' @export
`[.canobs_plan` <- function(x, ...) {
   r <- NextMethod()
   if (is.data.frame(r)) { attr(r, "out_dir") <- attr(x, "out_dir"); class(r) <- class(x) }
   r
}
