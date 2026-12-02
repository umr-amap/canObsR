#' Does ODM use the NVIDIA GPU, and if not, why?
#'
#' @description
#' Says why ODM does or does not use the NVIDIA GPU for the dense matching (depth maps, the step of ODM that uses it),
#' in a few seconds and without running ODM:
#' * the **computer**: NVIDIA driver (`nvidia-smi`), start of CUDA as ODM checks it, ODM's dummy `nvcuda.dll`
#'   (Windows), power settings (battery, energy saver, power limit of the GPU), memory of the GPU;
#' * the **logs of [generate_mosaics()]** (`out_dir/logs/`), date by date: GPU used, GPU idle, or OpenMVS failed on the
#'   GPU and ODM computed on the processor (ODM does so silently: `OpenMVS failed with GPU ... Falling back to CPU`),
#'   with the messages of OpenMVS about CUDA.
#'
#' It ends with the probable cause and what to do.
#'
#' With `test = TRUE`, it also runs the dense matching of OpenMVS for a few minutes on a scene of an ODM project, while
#' the GPU is watched, and shows all the messages of OpenMVS. A scene exists only while a date is being processed:
#' canobsR empties the project of each date once its mosaic is made. So pause [generate_mosaics()] during the depth
#' maps of a date (Escape, or close R), or run it with `keep_projects = TRUE`, then run this test.
#'
#' Frequent causes of an unused GPU: ODM's dummy `nvcuda.dll` (renamed by [canobs_setup()]); a laptop in power saving
#' mode or on battery (Windows: Settings > System > Power > "Best performance", and the profile of the maker's
#' software); a GPU without enough memory for the depth maps (then `downscale_factor_depth_map = 4`); a driver updated
#' without restarting the computer.
#'
#' @param out_dir character. `out_dir` of [generate_mosaics()], whose logs are read. Default: the last
#'   [generate_mosaics()] run on this computer. `NULL` when there was none: only the computer is checked.
#' @param test logical. Also runs OpenMVS on a scene of a project in `out_dir` (see Description).
#' @param seconds numeric. Maximum duration of the test.
#' @return Invisibly, a list: `cause`, `fix`, `checks` (status and text of each check), `dates` (what the logs say
#'   per date), and `test` (results of the test of OpenMVS, if run).
#' @export
#' @examples
#' \dontrun{
#' canobs_check_odm_gpu()                                  # logs of the last generate_mosaics()
#' canobs_check_odm_gpu("D:/bouamir/2_mosaics")            # logs of another run
#' canobs_check_odm_gpu("D:/bouamir/2_mosaics", test = TRUE)
#' }
canobs_check_odm_gpu <- function(out_dir = canobs_config()$last_out_dir, test = FALSE, seconds = 240) {
   cfg <- canobs_config()
   odm <- .find_odm(cfg$odm_path)
   if (is.null(odm)) stop("ODM not found: canobsR::canobs_install_odm()", call. = FALSE)
   logs <- character()
   if (!is.null(out_dir)) {
      if (!dir.exists(out_dir)) stop("Folder not found: ", out_dir, " (out_dir of generate_mosaics())", call. = FALSE)
      logs <- list.files(file.path(out_dir, "logs"), "^chunk_.*\\.log$", full.names = TRUE)
      if (!length(logs)) logs <- list.files(out_dir, "^chunk_.*\\.log$", full.names = TRUE, recursive = TRUE)
   }
   d <- .canobs_call("timesift_odm", "gpu_diagnosis", odm_path = odm,
                     log_files = I(normalizePath(logs, winslash = "/")), .echo = FALSE)
   bar <- strrep("=", 100)
   message(bar, "\ncanobs_check_odm_gpu(): ODM ", .odm_version(odm), " (", odm, ")",
           if (length(logs)) paste0("\n  logs: ", length(logs), " chunk(s) in ", file.path(out_dir, "logs")), "\n", bar)
   for (ck in d$checks) .say(ck[[1]], ck[[2]])
   if (length(d$dates)) {
      tab <- do.call(rbind, lapply(d$dates, function(x) data.frame(chunk = sub("\\.log$", "", x$log), date = x$epoch,
                                                                   gpu = x$status)))
      message("\nper date (", nrow(tab), "):")
      message(paste(utils::capture.output(print(tab, row.names = FALSE)), collapse = "\n"))
      fb <- Filter(function(x) x$status == "fallback" && length(x$lines), d$dates)
      if (length(fb)) message("\nmessages about CUDA before ODM fell back to the processor (", fb[[1]]$epoch, "):\n",
                              paste("   ", unlist(fb[[1]]$lines), collapse = "\n"))
   }
   message("\n", if (nzchar(d$cause %||% "")) paste0("PROBABLE CAUSE: ", d$cause) else
              "nothing found that would prevent ODM from using the GPU",
           if (nzchar(d$fix %||% "")) paste0("\nWHAT TO DO: ", d$fix))
   if (isTRUE(test)) d$test <- .probe_openmvs(odm, out_dir, seconds)
   message(bar)
   invisible(d)
}

# test of OpenMVS on a scene of a project (only while a date is processed, or with keep_projects = TRUE)
.probe_openmvs <- function(odm, out_dir, seconds) {
   sc <- if (is.null(out_dir)) character() else
      list.files(out_dir, pattern = "^scene\\.mvs$", recursive = TRUE, full.names = TRUE)
   sc <- sc[!grepl("timesift_block", sc)]
   if (!length(sc)) {
      .say("no", "test of OpenMVS not run: no OpenMVS scene (scene.mvs) in ", out_dir %||% "(no out_dir)", ". canobsR ",
           "empties the project of each date once its mosaic is made: pause generate_mosaics() during the depth maps ",
           "of a date, or run it with keep_projects = TRUE, then canobs_check_odm_gpu(test = TRUE) again. With a ",
           "stage_dir, give it: canobs_check_odm_gpu(\"<stage_dir>\", test = TRUE).")
      return(invisible(NULL))
   }
   message("\nTest of OpenMVS on ", sc[1], " (", seconds, " s at most, nothing of the project is modified)...")
   r <- .canobs_call("timesift_odm", "probe_openmvs_gpu", odm_path = odm, scene = normalizePath(sc[1], winslash = "/"),
                     seconds = seconds, .echo = FALSE)
   if (length(r$gpus)) {
      if (isTRUE(r$gpu_used)) .say("ok", "OpenMVS uses the GPU: up to ", r$gpu_mem_mb, " MB and ", r$gpu_util, " % during the test")
      else .say("ko", "OpenMVS does NOT use the GPU (", r$gpu_mem_mb, " MB, ", r$gpu_util, " % during ", r$seconds, " s)")
   }
   if (length(r$cuda_lines)) {
      message("Messages of OpenMVS about CUDA / GPU:")
      message(paste("   ", unlist(r$cuda_lines), collapse = "\n"))
   } else if (length(unlist(r$last_lines)) && any(nzchar(unlist(r$last_lines)))) {
      message("OpenMVS wrote nothing about CUDA / GPU. Its last messages:\n", paste("   ", unlist(r$last_lines), collapse = "\n"))
   }
   invisible(r)
}

`%||%` <- function(a, b) if (is.null(a)) b else a
