# How canobsR runs its Python code (canobspy).
#
# Python always runs in a separate process (python -m canobspy ...), with the conda environment created by
# canobs_setup(), never inside the R session (no reticulate):
#  - R (terra, sf) and Python (GDAL of conda-forge) load different versions of GDAL and PROJ: in the same process
#    they can conflict (crash, "proj.db" errors). R packages also set PROJ_LIB / GDAL_DATA for their own GDAL; the
#    child process gets the values of the conda environment instead;
#  - a failure of Python leaves R alive, and Esc / Ctrl+C in R stops the Python process;
#  - the R session is never bound to a Python: no "restart R" problems with other packages that use Python.

.canobs_config_dir <- function() gsub("\\\\", "/", tools::R_user_dir("canobsR", which = "config"))
.canobs_config_file <- function() file.path(.canobs_config_dir(), "config.rds")

#' Configuration saved by canobs_setup()
#'
#' @return A list (`conda`, `envname`, `envdir`, `python`, `odm_path`, `versions`, ...), or NULL if
#'   [canobs_setup()] has never been run on this computer.
#' @export
canobs_config <- function() {
   f <- .canobs_config_file()
   if (file.exists(f)) readRDS(f) else NULL
}

.is_windows <- function() .Platform$OS.type == "windows"

# python executable of a conda environment folder
.env_python_of <- function(envdir) {
   p <- if (.is_windows()) file.path(envdir, "python.exe") else file.path(envdir, "bin", "python")
   if (file.exists(p)) normalizePath(p, winslash = "/") else NULL
}

# Environment variables of an activated conda environment (what "conda activate" does), for the child process
.env_vars <- function(envdir) {
   envdir <- normalizePath(envdir, winslash = "/", mustWork = FALSE)
   if (.is_windows()) {
      bins <- file.path(envdir, c("", "Library/mingw-w64/bin", "Library/usr/bin", "Library/bin", "Scripts", "bin"))
      share <- file.path(envdir, "Library", "share")
   } else {
      bins <- file.path(envdir, "bin")
      share <- file.path(envdir, "share")
   }
   path <- paste(c(normalizePath(bins, winslash = "\\", mustWork = FALSE), Sys.getenv("PATH")),
                 collapse = .Platform$path.sep)
   v <- c(PATH = path, CONDA_PREFIX = envdir, PYTHONNOUSERSITE = "1", PYTHONIOENCODING = "utf-8",
          PYTHONUNBUFFERED = "1", PYTHONHOME = "",
          # canobspy is run from the R package itself: always the version of the installed canobsR
          PYTHONPATH = normalizePath(system.file("python", package = "canobsR"), winslash = "/", mustWork = FALSE))
   for (x in list(c("GDAL_DATA", "gdal"), c("PROJ_DATA", "proj"), c("PROJ_LIB", "proj"))) {
      d <- file.path(share, x[2])
      v[x[1]] <- if (dir.exists(d)) d else ""
   }
   v["GDAL_DRIVER_PATH"] <- ""
   # floating licence of Metashape (licence server), recorded by canobs_activate_metashape(server = ...)
   srv <- canobs_config()$metashape_server
   if (!is.null(srv) && !nzchar(Sys.getenv("agisoft_LICENSE"))) v["agisoft_LICENSE"] <- srv
   v
}

# Runs python of the environment with args; output shown live and appended to `log`; returns processx::run() result
.canobs_python <- function(args, python = NULL, envdir = NULL, echo = TRUE, log = NULL, error_on_status = FALSE,
                           timeout = Inf) {
   if (is.null(python)) {
      cfg <- canobs_config()
      if (is.null(cfg) || is.null(cfg$python) || !file.exists(cfg$python))
         stop("The Python environment of canobsR is not installed (or has moved): run canobsR::canobs_setup() once.",
              call. = FALSE)
      python <- cfg$python; envdir <- cfg$envdir
   }
   .check_python_exe(python)
   if (is.null(envdir)) envdir <- if (.is_windows()) dirname(python) else dirname(dirname(python))
   cb <- function(line, proc) {
      if (echo) cat(line, "\n", sep = "")
      if (!is.null(log)) cat(line, "\n", sep = "", file = log, append = TRUE)
   }
   # -P: the current folder is not put first in the search path of the modules, so that a folder named canobspy
   # in the working directory of R (a copy of the code, an old version) cannot replace the canobspy of the package
   processx::run(python, c("-u", "-P", args), env = c("current", .env_vars(envdir)), error_on_status = error_on_status,
                 stdout_line_callback = cb, stderr_line_callback = cb, timeout = timeout,
                 windows_hide_window = TRUE, cleanup_tree = TRUE)
}

# A Python executable of 0 byte (seen after a disk or conda cache problem) gives obscure errors: say how to repair
.check_python_exe <- function(python) {
   if (file.exists(python) && isTRUE(file.size(python) == 0))
      stop("The Python of the canobsR environment is an empty file (", python, "): the environment is damaged. ",
           "Rebuild it: canobsR::canobs_setup(reinstall = TRUE).", call. = FALSE)
   invisible(TRUE)
}

# Folder of the canobspy of the installed package; the one actually imported by Python is checked against it
.canobspy_dir <- function() normalizePath(system.file("python", "canobspy", package = "canobsR"), winslash = "/",
                                          mustWork = FALSE)
.same_dir <- function(a, b) {
   a <- normalizePath(a, winslash = "/", mustWork = FALSE); b <- normalizePath(b, winslash = "/", mustWork = FALSE)
   if (.is_windows()) tolower(a) == tolower(b) else a == b
}
.check_origin <- function(origin, log = NULL) {
   if (is.null(origin)) return(invisible(TRUE))
   if (!is.null(log)) cat("[canobsR] canobspy loaded from ", origin, "\n", sep = "", file = log, append = TRUE)
   if (!.same_dir(origin, .canobspy_dir()))
      warning("Python loaded canobspy from ", origin, ", not from the installed canobsR (", .canobspy_dir(), "): ",
              "another copy of canobspy is found first (PYTHONPATH, or a package installed in the environment). ",
              "Remove it, or run canobsR::canobs_sitrep().", call. = FALSE)
   invisible(TRUE)
}

# Calls canobspy.<module>.<fun>(...) in the Python environment of canobsR and returns its result (from JSON).
# Arguments are sent as JSON: NULL -> None, length-1 vectors -> scalars, use I() or as.list() for lists.
.canobs_call <- function(module, fun, ..., .echo = TRUE) {
   args <- list(...)
   args <- args[!vapply(args, is.null, TRUE)]
   fa <- tempfile("canobs_args_", fileext = ".json"); fr <- tempfile("canobs_res_", fileext = ".json")
   on.exit(unlink(c(fa, fr)), add = TRUE)
   if (length(args)) jsonlite::write_json(args, fa, auto_unbox = TRUE, null = "null", na = "null", digits = NA)
   else writeLines("{}", fa)
   # output also written to the log file set by generate_mosaics() / align_mosaics() (option canobsR.call_log)
   res <- .canobs_python(c("-m", "canobspy", "call", module, fun, fa, fr), echo = .echo, log = getOption("canobsR.call_log"))
   if (!file.exists(fr)) {
      stop("Python stopped before the end of canobspy.", module, ".", fun, "() (exit status ", res$status,
           "). See the messages above.", call. = FALSE)
   }
   out <- jsonlite::read_json(fr, simplifyVector = FALSE)
   .check_origin(out$origin, getOption("canobsR.call_log"))
   if (!isTRUE(out$ok)) stop("canobspy.", module, ".", fun, "(): ", out$error, call. = FALSE)
   out$result
}
