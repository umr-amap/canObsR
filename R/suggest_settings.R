# Performance model of generate_mosaics() with ODM, from the measures of November 2026 (see the comments).
# Reference computer: verzy, 2 x Xeon Silver 4216 (64 threads), 101.6 GB, Quadro RTX 6000, cpu_score 1.72 s.
#  - SfM block (16 threads): test data 133 images 14.6 min; Mbalmayo 5115 images 852 min (detect 107, match 142,
#    tracks 8, reconstruct 405, export + undistortion 176). Reconstruction ~ N^1.21, the rest ~ N.
#  - laptop i7-13850HX (cpu_score 0.63): SfM 6.7 min for 133 images -> time ~ cpu_score^0.85.
#  - dates, default quality (depth maps at half size): test data ~26 min per date of 44 images (12 + 0.33 / image);
#    Mbalmayo date of 459 images 252 min with the dense fusion by parts (tiling, memory) -> + 0.19 min / image.
#    1/4 depth maps: ~10 min per date of 44 images (5 + 0.12 / image). Laptop -> time ~ cpu_score^0.75.
#  - dates in parallel: 3 at a time took 0.70 x the time of one at a time -> speed-up k^0.33.
#  - colour correction: 16 processes, ~1.1 s per image; copy from a network drive: 5115 images in 23 min.
#  - memory of the fusion of the depth maps of a date: 3 + 0.27 GB per image at half size (31-58 images measured;
#    459 images did not fit in 70 GB), 4 x less per image at 1/4.
#  - disk: SfM block 0.044 GB per image; date being processed 0.23 GB per image + depth maps 0.11 GB per image at
#    half size (Mbalmayo: 50 GB of depth maps + 107 GB of project for 459 images); images copied (stage_dir) 0.01.
.perf <- list(
   cpu_ref = 1.72, sfm_rate = 0.0209 + 0.0278 + 0.0015 + 0.0344, rec_min = 405, rec_n = 5115, rec_exp = 1.21,
   sfm_exp = 0.85, date_exp = 0.75,
   date = list(`2` = c(fixed = 12, per_img = 0.33, tiled = 0.19), `4` = c(fixed = 5, per_img = 0.12, tiled = 0.05)),
   colour = 0.018, copy = 0.0045, no_gpu = 4.0, par_exp = 0.33,
   ram_base = 3, ram_img = 0.27, sfm_ram_base = 8, sfm_ram_img = 0.0065, detect_thread = 1.4,
   disk_stage = 0.010, disk_block = 0.044, disk_epoch = 0.23, disk_dmap = 0.11,
   low = 0.75, high = 1.4)

# Estimate for one chunk: images per date (vector), machine (list from canobspy machine_report), depth factor
.estimate_chunk <- function(n, m, depth = 2, staged = FALSE, n_max = max(n)) {
   p <- .perf; N <- sum(n); d <- as.character(depth)
   f <- (if (is.null(m$cpu_score)) p$cpu_ref else m$cpu_score) / p$cpu_ref
   gpu <- length(m$gpus) > 0
   budget <- if (is.null(m$memory_budget_gb)) 16 else m$memory_budget_gb
   sfm <- (p$sfm_rate * N + p$rec_min * (N / p$rec_n)^p$rec_exp + 3) * f^p$sfm_exp
   # memory of the fusion of the depth maps of each date: ODM fuses by parts when the system refuses the memory, i.e.
   # beyond the free virtual memory (Windows: RAM + page file), not beyond the budget of canobsR
   need <- p$ram_base + p$ram_img * n * (2 / depth)^2
   need_max <- p$ram_base + p$ram_img * n_max * (2 / depth)^2
   fuse_mem <- if (!is.null(m$commit_available_gb)) m$commit_available_gb else
      if (!is.null(m$ram_available_gb)) m$ram_available_gb else budget
   tiled <- need > fuse_mem
   k <- max(1, min(floor(budget / need_max), floor(m$cores / 8), length(n),
                   if (gpu) max(1, floor(max(vapply(m$gpus, function(g) as.numeric(g$mem_total_mb), 0)) / 1500)) else 8))
   cf <- p$date[[d]]
   t_date <- (cf[["fixed"]] + n * (cf[["per_img"]] + cf[["tiled"]] * tiled)) * f^p$date_exp *
      (if (gpu) 1 else p$no_gpu) + p$colour * n * f
   # dates in parallel: faster with a GPU (one date on the GPU while another uses the processors); without GPU,
   # they share the same processors (Linux laptop, 16 processors, 02/12/2026: 3 dates in 100 min, 2 at a time)
   dates <- sum(t_date) / (if (gpu) k^p$par_exp else 1)
   copy <- if (staged) p$copy * N else 0
   total <- sfm + dates + copy
   big <- 1 + 0.25 * max(0, log2(N / p$rec_n))                        # beyond the largest block measured
   # SfM memory: the feature detection uses as many threads as the memory budget allows (at most 16), so only the
   # reconstruction (~6.5 MB per image) can exceed the RAM
   threads <- max(1, min(16, floor((budget - p$sfm_ram_base) / p$detect_thread)))
   list(images = N, sfm_min = sfm, dates_min = dates, copy_min = copy, total_min = total,
        low_min = total * p$low, high_min = total * p$high * big, parallel = k, tiled = sum(tiled),
        date_ram_gb = need_max, sfm_threads = threads,
        sfm_ram_gb = max(p$sfm_ram_base + threads * p$detect_thread, p$sfm_ram_base + p$sfm_ram_img * N),
        rec_ram_gb = p$sfm_ram_base + p$sfm_ram_img * N,
        disk_gb = N * (p$disk_block + if (staged) p$disk_stage else 0) +
           k * n_max * (p$disk_epoch + p$disk_dmap * (2 / depth)^2) + 10)
}


#' Suggest the settings of generate_mosaics() for a computer and a series of flights
#'
#' @description
#' Measures the computer it runs on (processors, speed of one core, RAM, virtual memory, NVIDIA GPU, free disk,
#' network drives) and reads the flight folders (dates, images per date, cameras, drones), then estimates, with a
#' model built on the measures of the package on a laptop and a server (November 2026), the time, memory and disk
#' needed for several chunk sizes. It prints a summary, the suggested settings and draws the estimates; the result
#' can be given to [plan_mosaics()] and [generate_mosaics()] (`settings = `), or the settings typed by hand.
#'
#' The estimates are indicative (low and high bounds: about -25 % / +40 %, wider for blocks larger than those
#' measured): they are for ODM; Metashape is usually faster for the SfM of large blocks.
#'
#' @param flights_dir character. Folder with one subfolder per flight (as for [generate_mosaics()]).
#' @param out_dir character. Folder of the results (to check its free disk). NULL: not checked.
#' @param stage_dir character. Local folder where the images of each chunk would be copied (see
#'   [generate_mosaics()]): suggested automatically if `flights_dir` is on a network drive.
#' @param quality `"default"` (depth maps at half the image size) or `"fast"` (1/4: 2 to 3 times faster for the dates,
#'   same geometry measured, less detail in the 3D surface).
#' @param dates_per_chunk integer. Number of dates per chunk wanted (more dates: more mosaics consistent together,
#'   fewer chunks to align, but longer and heavier chunks). The largest chunk size up to it that fits the computer
#'   is suggested.
#' @param max_days_per_chunk numeric. Longest time accepted for one chunk (high estimate), in days.
#' @param plot logical. Draws the estimates.
#' @param benchmark logical. Measures the speed of one core (3 s).
#'
#' @return An object of class `canobs_settings` (printed as a summary): `settings` (list of arguments for
#'   [generate_mosaics()]: `chunk_size`, `downscale_factor_depth_map`, `n_cores`, `parallel_epochs`, `sfm_cores`,
#'   `stage_dir`, `tmp_dir`), `machine`, `data` (one row per flight folder), `drones` (one row per drone),
#'   `options` (estimates for each chunk size), `notes`.
#' @export
#'
#' @examples
#' \dontrun{
#' s <- suggest_settings("X:/drone/Mbalmayo", out_dir = "E:/Mbalmayo/mosaics", stage_dir = "E:/Mbalmayo/stage")
#' plan <- plan_mosaics("X:/drone/Mbalmayo", "E:/Mbalmayo/mosaics", settings = s)
#' generate_mosaics(plan, settings = s, chunks = "chunk_001")
#' }
suggest_settings <- function(flights_dir, out_dir = NULL, stage_dir = NULL, quality = c("default", "fast"),
                             dates_per_chunk = 10, max_days_per_chunk = 4, plot = TRUE, benchmark = TRUE) {
   quality <- match.arg(quality)
   if (!dir.exists(flights_dir)) stop("Folder not found: ", flights_dir, call. = FALSE)
   flights_dir <- normalizePath(flights_dir, winslash = "/")
   depth <- if (quality == "fast") 4L else 2L
   message("reading the flight folders and measuring the computer...")
   paths <- unique(c(flights_dir, out_dir, stage_dir, tempdir()))
   m <- .canobs_call("resources", "machine_report", paths = I(paths), benchmark = benchmark, .echo = FALSE)
   fl <- .canobs_call("flights", "data_report", flights_dir = flights_dir, .echo = FALSE)
   data <- do.call(rbind, lapply(fl, function(r) data.frame(
      folder = r$folder, date = .nz(r$date), drone = .nz(r$drone), epoch = .nz(r$epoch), n_images = r$n_images,
      camera = .nz(r$camera), megapixels = if (is.null(r$megapixels)) NA else r$megapixels, stringsAsFactors = FALSE)))
   data <- data[!is.na(data$epoch) & data$n_images > 0, , drop = FALSE]
   if (!nrow(data)) stop("No flight folder with a date and images in ", flights_dir, call. = FALSE)
   remote <- isTRUE(m$disks[[flights_dir]]$remote)
   if (is.null(stage_dir) && remote) stage_dir <- NA_character_          # suggested, to be chosen
   staged <- !is.null(stage_dir)
   work_dir <- if (staged && !is.na(stage_dir)) stage_dir else out_dir
   free <- if (is.null(work_dir)) NA_real_ else .nz(m$disks[[work_dir]]$free_gb, NA_real_)

   # drones (folder names) and their dates: each drone is planned in its own chunks
   ep <- stats::aggregate(n_images ~ epoch + drone, data, sum)
   drones <- do.call(rbind, lapply(split(ep, ep$drone), function(g) {
      cams <- unique(data$camera[data$drone == g$drone[1]])
      data.frame(drone = g$drone[1], cameras = paste(stats::na.omit(cams), collapse = " + "), dates = nrow(g),
                 images = sum(g$n_images), per_date_median = stats::median(g$n_images), per_date_max = max(g$n_images),
                 stringsAsFactors = FALSE)
   }))
   drones <- drones[order(-drones$images), , drop = FALSE]; rownames(drones) <- NULL

   # estimates for several chunk sizes (each drone split in even chunks, as plan_mosaics() does)
   sizes <- sort(unique(c(3, 5, 8, 10, 12, 15, 20, dates_per_chunk)))
   sizes <- sizes[sizes <= max(drones$dates)]
   if (!length(sizes)) sizes <- max(drones$dates)
   opts <- do.call(rbind, lapply(sizes, function(cs) {
      est <- lapply(split(ep, ep$drone), function(g) {
         k <- ceiling(nrow(g) / cs); per <- nrow(g) / k
         # one chunk: its real dates; several: a typical chunk (mean images per date), the largest date setting the
         # memory and the disk of the dates
         n <- if (k == 1) g$n_images else rep(mean(g$n_images), round(per))
         e <- .estimate_chunk(n, m, depth, staged, n_max = max(g$n_images)); e$chunks <- k; e
      })
      big <- est[[which.max(vapply(est, function(e) e$images, 0))]]
      data.frame(chunk_size = cs, chunks = sum(vapply(est, function(e) e$chunks, 0)),
                 images_per_chunk = round(big$images),
                 hours_per_chunk = round(big$total_min / 60, 1), low_h = round(big$low_min / 60, 1),
                 high_h = round(big$high_min / 60, 1),
                 days_total = round(sum(vapply(est, function(e) e$total_min * e$chunks, 0)) / 1440, 1),
                 low_days = round(sum(vapply(est, function(e) e$low_min * e$chunks, 0)) / 1440, 1),
                 high_days = round(sum(vapply(est, function(e) e$high_min * e$chunks, 0)) / 1440, 1),
                 disk_gb = round(big$disk_gb), sfm_ram_gb = round(big$sfm_ram_gb), rec_ram_gb = big$rec_ram_gb,
                 date_ram_gb = round(big$date_ram_gb),
                 dates_tiled = big$tiled, parallel = big$parallel)
   }))
   ram <- .nz(m$ram_total_gb, NA_real_)
   opts$disk_ok <- is.na(free) | opts$disk_gb <= 0.85 * free
   opts$ram_ok <- is.na(ram) | opts$rec_ram_gb <= 0.85 * ram
   opts$time_ok <- opts$high_h <= 24 * max_days_per_chunk
   opts$fits <- opts$disk_ok & opts$ram_ok & opts$time_ok
   cand <- opts[opts$chunk_size <= dates_per_chunk & opts$fits, , drop = FALSE]
   pick <- if (nrow(cand)) max(cand$chunk_size) else min(opts$chunk_size)
   best <- opts[opts$chunk_size == pick, ]

   notes <- character(0)
   why <- function(r) paste(c(
      if (!r$disk_ok) paste0("disk ", r$disk_gb, " GB needed, ", round(free), " GB free in ", work_dir),
      if (!r$ram_ok) paste0("memory of the SfM ~", round(r$rec_ram_gb), " GB, RAM ", round(ram), " GB"),
      if (!r$time_ok) paste0("up to ", r$high_h, " h per chunk, more than ", max_days_per_chunk, " days")), collapse = "; ")
   target <- opts[opts$chunk_size == max(opts$chunk_size[opts$chunk_size <= dates_per_chunk]), ]
   if (nrow(target) && !target$fits) notes <- c(notes, paste0("chunks of ", target$chunk_size, " dates do not fit: ",
                                                               why(target)))
   if (!nrow(cand)) notes <- c(notes, paste0("no chunk size fits this computer",
      if (!best$disk_ok) paste0(" (even ", best$chunk_size, " dates need ", best$disk_gb, " GB of disk)"),
      ": the smallest is shown; free some disk, choose another out_dir / stage_dir, or use another computer"))
   if (best$dates_tiled > 0) notes <- c(notes, paste0(
      "the depth maps of a date of ", round(drones$per_date_median[1]), " to ", round(drones$per_date_max[1]),
      " images need ~", round(.perf$ram_base + .perf$ram_img * drones$per_date_median[1] * (2 / depth)^2), " to ",
      best$date_ram_gb, " GB to be fused at once, more than the ",
      round(.nz(m$commit_available_gb, .nz(m$ram_available_gb, 0))), " GB of memory free: ODM fuses them by parts ",
      "(same depth maps, slower, counted in the estimate)",
      if (!is.null(m$commit_limit_gb)) paste0("; Windows virtual memory (RAM + page file): ", round(m$commit_limit_gb),
         " GB: a larger page file on a disk with space may avoid it (ask the administrator)")))
   if (!length(m$gpus)) notes <- c(notes, "no NVIDIA GPU: the dense matching runs on the processors (each date about 4 x slower)")
   if (nzchar(.nz(m$power_warning, ""))) notes <- c(notes, m$power_warning)
   if (nzchar(.nz(m$power_plan_note, ""))) notes <- c(notes, m$power_plan_note)
   if (remote) notes <- c(notes, paste0(flights_dir, " is on a network drive: give generate_mosaics() a local ",
                                        "stage_dir (the images of each chunk are copied there, then deleted)"))
   tfree <- .nz(m$disks[[tempdir()]]$free_gb, NA_real_)
   if (!is.na(tfree) && tfree < 10) notes <- c(notes, paste0("only ", tfree, " GB free on the disk of the temporary ",
                                                             "folder of R (", dirname(tempdir()), "): free some space"))
   mixed <- tapply(data$camera, data$drone, function(x) length(unique(stats::na.omit(x))))
   if (any(mixed > 1)) notes <- c(notes, paste0("several cameras under the same drone name (",
      paste(ifelse(nzchar(names(mixed)[mixed > 1]), names(mixed)[mixed > 1], "main drone"), collapse = ", "),
      "): processed together in the same chunks; see check_flights() to put them apart"))
   big_dates <- ep[ep$n_images > 1.8 * stats::median(ep$n_images), , drop = FALSE]
   if (nrow(big_dates)) notes <- c(notes, paste0("date(s) with many more images than the others: ",
      paste0(big_dates$epoch, " (", big_dates$n_images, ")", collapse = ", "), "; two flights of the same date? ",
      "(check_flights())"))
   if (nrow(drones) > 1) notes <- c(notes, paste0(nrow(drones), " drones (from the folder names): each one in its own chunks"))

   settings <- list(chunk_size = as.integer(pick), downscale_factor_depth_map = depth, n_cores = "auto",
                    parallel_epochs = "auto", sfm_cores = "auto",
                    stage_dir = if (staged && !is.na(stage_dir)) stage_dir else NULL,
                    tmp_dir = if (!is.null(work_dir) && !is.na(work_dir)) file.path(work_dir, "_tmp") else NULL)
   res <- structure(list(settings = settings, machine = m, data = data, drones = drones, options = opts,
                         notes = notes, quality = quality, flights_dir = flights_dir, stage_suggested = staged && is.na(stage_dir),
                         free_gb = free, work_dir = work_dir), class = "canobs_settings")
   print(res)
   if (plot) plot(res)
   invisible(res)
}

.nz <- function(x, default = NA_character_) if (is.null(x) || length(x) == 0) default else x

#' @export
print.canobs_settings <- function(x, ...) {
   old <- options(width = max(160, getOption("width"))); on.exit(options(old))
   m <- x$machine; s <- x$settings; b <- x$options[x$options$chunk_size == s$chunk_size, ]
   rule <- strrep("=", 100)
   g <- if (length(m$gpus)) paste0(m$gpus[[1]]$name, " (", round(m$gpus[[1]]$mem_total_mb / 1024), " GB)") else "none (NVIDIA)"
   cat(rule, "\nsuggest_settings(): ", x$flights_dir, "\n", rule, "\n", sep = "")
   cat("COMPUTER  ", m$cores, " processors, one core ", .nz(m$cpu_score, "?"), " s (verzy 1.72, recent laptop 0.63; ",
       "lower is faster)\n          RAM ", round(.nz(m$ram_total_gb, NA)), " GB (", round(.nz(m$ram_available_gb, NA)),
       " free, ", round(.nz(m$memory_budget_gb, NA)), " for ODM)",
       if (!is.null(m$commit_limit_gb)) paste0(", virtual memory ", round(m$commit_limit_gb), " GB"), "; GPU ", g, "\n",
       "          disk: ", if (is.na(x$free_gb)) "not checked (give out_dir / stage_dir)" else
          paste0(round(x$free_gb), " GB free in ", x$work_dir), "\n", sep = "")
   cat("DATA      ", nrow(x$data), " flights, ", sum(x$drones$dates), " dates, ", sum(x$data$n_images), " images; ",
       "megapixels ", paste(unique(stats::na.omit(x$data$megapixels)), collapse = ", "), "\n", sep = "")
   d <- x$drones; d$drone[!nzchar(d$drone)] <- "(main)"
   cat(paste("          ", utils::capture.output(print(d, row.names = FALSE)), collapse = "\n"), "\n", sep = "")
   cat("ESTIMATES (ODM, quality \"", x$quality, "\"; hours per chunk of the largest drone, days for the whole series)\n", sep = "")
   o <- x$options
   o <- data.frame(dates = o$chunk_size, chunks = o$chunks, images = o$images_per_chunk,
                   `hours/chunk` = sprintf("%s (%s-%s)", o$hours_per_chunk, o$low_h, o$high_h),
                   `days/series` = sprintf("%s (%s-%s)", o$days_total, o$low_days, o$high_days),
                   `disk GB` = o$disk_gb, `RAM SfM` = o$sfm_ram_gb, `RAM date` = o$date_ram_gb,
                   `dates tiled` = o$dates_tiled, fits = ifelse(o$fits, "yes", "no"),
                   ` ` = ifelse(o$chunk_size == s$chunk_size, "<--", ""), check.names = FALSE)
   cat(paste("  ", utils::capture.output(print(o, row.names = FALSE)), collapse = "\n"), "\n", sep = "")
   cat("SETTINGS  plan <- plan_mosaics(flights_dir, out_dir, settings = s); generate_mosaics(plan, settings = s)\n",
       "          (s: this object), or by hand:\n", sep = "")
   cat("          chunk_size = ", s$chunk_size, ", downscale_factor_depth_map = ", s$downscale_factor_depth_map,
       ", n_cores = \"auto\", parallel_epochs = \"auto\", sfm_cores = \"auto\"",
       if (!is.null(s$stage_dir)) paste0(",\n          stage_dir = \"", s$stage_dir, "\""),
       if (isTRUE(x$stage_suggested)) ",\n          stage_dir = \"<a local folder with space>\"",
       if (!is.null(s$tmp_dir)) paste0(", tmp_dir = \"", s$tmp_dir, "\""), "\n", sep = "")
   cat("          one chunk: ~", b$hours_per_chunk, " h (", b$low_h, "-", b$high_h, "), ", b$disk_gb, " GB of disk, ",
       "SfM ", b$sfm_ram_gb, " GB of RAM; whole series: ~", b$days_total, " days (", b$low_days, "-", b$high_days, ")\n", sep = "")
   if (length(x$notes)) cat("NOTES\n", paste0("  * ", x$notes, collapse = "\n"), "\n", sep = "")
   cat(rule, "\n")
   invisible(x)
}

#' @export
plot.canobs_settings <- function(x, ...) {
   o <- x$options; s <- x$settings$chunk_size
   op <- graphics::par(mfrow = c(1, 2), mar = c(4.2, 4.2, 3, 1)); on.exit(graphics::par(op))
   band <- function(y, lo, hi, ylab, main) {
      graphics::plot(o$chunk_size, y, type = "n", ylim = c(0, max(hi)), xlab = "dates per chunk", ylab = ylab,
                     main = main, cex.main = 0.95)
      graphics::polygon(c(o$chunk_size, rev(o$chunk_size)), c(lo, rev(hi)), col = grDevices::adjustcolor("steelblue", 0.25),
                        border = NA)
      graphics::lines(o$chunk_size, y, lwd = 2, col = "steelblue4")
      graphics::segments(o$chunk_size, lo, o$chunk_size, hi, col = "steelblue4")
      graphics::points(o$chunk_size, y, pch = ifelse(o$fits, 19, 4), col = ifelse(o$fits, "steelblue4", "firebrick"))
      graphics::abline(v = s, lty = 2, col = "grey40")
   }
   band(o$hours_per_chunk, o$low_h, o$high_h, "hours", "Time of one chunk (largest drone)")
   band(o$days_total, o$low_days, o$high_days, "days", "Time of the whole series")
   graphics::legend("topright", c("estimate", "fits the computer", "does not fit", "suggested"), bty = "n", cex = 0.8,
                    lty = c(1, NA, NA, 2), pch = c(NA, 19, 4, NA), col = c("steelblue4", "steelblue4", "firebrick", "grey40"))
   invisible(x)
}
