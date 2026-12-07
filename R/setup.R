# Installation and diagnosis of what canobsR needs outside R: conda, the Python environment (canobspy, GDAL,
# AROSICS), and the photogrammetry engines (ODM, Metashape). See vignette("installation", package = "canobsR").
#
# Design rules:
#  - Windows, macOS and Linux; with or without an existing conda; without administrator rights;
#  - never modifies an existing Python or conda environment: everything goes into a dedicated environment;
#  - conda-forge packages only (--override-channels): no Anaconda "defaults" channel (licence of Anaconda Inc.);
#  - every step prints [OK], [--] (optional component absent) or [!!] (problem) and what to do about it;
#    the whole output (including conda's) goes to a log file, to send with a bug report.

# packages of the environment; normally installed from the explicit list of the platform (inst/python/locks,
# made by make_locks.py): no solving, same versions for everybody. These specs are only used where no list exists.
.canobs_pkgs <- c("python=3.12", "arosics>=1.14", "gdal>=3.10", "numpy", "pillow", "pip", "setuptools")

.conda_platform <- function() {
   os <- Sys.info()[["sysname"]]; arm <- Sys.info()[["machine"]] %in% c("arm64", "aarch64")
   if (os == "Windows") "win-64" else if (os == "Darwin") (if (arm) "osx-arm64" else "osx-64")
   else if (os == "Linux" && !arm) "linux-64" else NA_character_
}

.lock_file <- function() {
   p <- .conda_platform()
   f <- if (is.na(p)) "" else system.file("python", "locks", paste0("canobs-", p, ".txt"), package = "canobsR")
   if (nzchar(f)) f else NULL
}

# ---- console + log ------------------------------------------------------------------------------------
.say <- function(status, ..., log = getOption("canobsR.setup_log")) {
   tag <- c(ok = "[OK]", no = "[--]", ko = "[!!]", info = "    ", step = "\n==>")[[status]]
   msg <- paste0(tag, " ", paste0(..., collapse = ""))
   message(msg)
   if (!is.null(log)) cat(format(Sys.time(), "%H:%M:%S"), msg, "\n", file = log, append = TRUE)
   invisible(msg)
}

# runs a program; its output is shown (filtered) and fully written in the log
.run <- function(cmd, args, echo = TRUE, env = NULL, log = getOption("canobsR.setup_log")) {
   if (!is.null(log)) cat("\n$", cmd, paste(args, collapse = " "), "\n", file = log, append = TRUE)
   cb <- function(line, proc) {
      if (!is.null(log)) cat(line, "\n", sep = "", file = log, append = TRUE)
      line <- trimws(sub(".*\r", "", line))          # progress bars: last state only
      # conda lists hundreds of packages: only its stages and the problems are shown (all is in the log)
      keep <- if (identical(echo, "conda")) grepl("^(Collecting|Solving|Downloading|Preparing|Verifying|Executing)|error|fail|conflict|unsatisf|denied|proxy|https?://", line, ignore.case = TRUE) &&
                 !grepl("conda-pypi|bit\\.ly|conda-forge/", line) else isTRUE(echo)
      if (keep && nzchar(line) && !grepl("^[#|%. ]*$|\\| *[0-9]+%", line)) message("      ", substr(line, 1, 110))
   }
   r <- tryCatch(processx::run(cmd, args, error_on_status = FALSE, env = if (is.null(env)) NULL else c("current", env),
                               stdout_line_callback = cb, stderr_line_callback = cb, windows_hide_window = TRUE),
                 error = function(e) list(status = 127L, stdout = "", stderr = conditionMessage(e)))
   if (r$status == 127L && !is.null(log)) cat(r$stderr, "\n", file = log, append = TRUE)
   r
}

.ascii_no_space <- function(p) !grepl("[^!-~]", p)

# Downloads url (or its mirrors) to dest. libcurl first; on Windows, then "wininet", which uses the proxy
# settings of Windows (libcurl ignores them: frequent cause of failures on institutional networks).
# Returns TRUE/FALSE; the reasons of the failures are written in the log.
.download <- function(urls, dest, min_size = 1e6) {
   old <- options(timeout = max(3600, getOption("timeout"))); on.exit(options(old), add = TRUE)
   methods <- c("libcurl", if (.is_windows()) "wininet")
   for (u in urls) for (m in methods) {
      ok <- tryCatch(suppressWarnings(utils::download.file(u, dest, mode = "wb", quiet = TRUE, method = m)) == 0,
                     error = function(e) {
                        log <- getOption("canobsR.setup_log")
                        if (!is.null(log)) cat("download failed (", m, "): ", u, ": ", conditionMessage(e), "\n",
                                               file = log, append = TRUE, sep = "")
                        FALSE
                     })
      if (ok && file.exists(dest) && file.size(dest) >= min_size) return(TRUE)
   }
   FALSE
}

# ---- conda ------------------------------------------------------------------------------------------
# conda executable (conda.exe on Windows, not conda.bat: it can be run without a shell)
.conda_exe <- function(p) {
   if (is.null(p) || !nzchar(p) || !file.exists(p)) return(NULL)
   if (.is_windows() && grepl("\\.bat$", p, ignore.case = TRUE)) {
      exe <- file.path(dirname(dirname(p)), "Scripts", "conda.exe")
      if (!file.exists(exe)) return(NULL)
      p <- exe
   }
   normalizePath(p, winslash = "/")
}

.find_conda <- function() {
   home <- path.expand("~")
   roots <- c(file.path(dirname(.default_conda_dir()), basename(.default_conda_dir())),
              file.path(home, c("miniforge3", "mambaforge", "miniconda3", "anaconda3", "Miniforge3", "Miniconda3", "Anaconda3")))
   if (.is_windows()) {
      la <- Sys.getenv("LOCALAPPDATA"); pd <- Sys.getenv("ProgramData", "C:/ProgramData")
      roots <- c(roots, "C:/canobs-miniforge3",
                 file.path(c(la, pd, "C:", file.path(la, "Programs")),
                           rep(c("miniforge3", "miniconda3", "anaconda3", "Miniforge3", "Miniconda3", "Anaconda3"), each = 4)))
      cand <- c(Sys.getenv("CONDA_EXE"), file.path(roots, "Scripts", "conda.exe"), Sys.which("conda"))
   } else {
      roots <- c(roots, "/opt/miniforge3", "/opt/miniconda3", "/opt/anaconda3", "/opt/conda", "/usr/local/miniconda3")
      cand <- c(Sys.getenv("CONDA_EXE"), file.path(roots, "bin", "conda"), Sys.which("conda"))
   }
   for (p in unique(cand[nzchar(cand)])) {
      exe <- .conda_exe(p)
      if (!is.null(exe)) return(exe)
   }
   NULL
}

.default_conda_dir <- function() {
   if (.is_windows()) {
      d <- file.path(Sys.getenv("LOCALAPPDATA"), "canobs", "miniforge3")
      # conda packages fail to install under paths with spaces or accents (frequent in Windows user names)
      if (!.ascii_no_space(d) || !nzchar(Sys.getenv("LOCALAPPDATA"))) d <- "C:/canobs-miniforge3"
      gsub("\\\\", "/", d)
   } else path.expand("~/.local/share/canobs/miniforge3")
}

.install_miniforge <- function(path) {
   os <- Sys.info()[["sysname"]]; arch <- Sys.info()[["machine"]]
   arm <- arch %in% c("arm64", "aarch64")
   file <- switch(os,
      Windows = "Miniforge3-Windows-x86_64.exe",
      Darwin = paste0("Miniforge3-MacOSX-", if (arm) "arm64" else "x86_64", ".sh"),
      paste0("Miniforge3-Linux-", if (arm) "aarch64" else "x86_64", ".sh"))
   url <- paste0("https://github.com/conda-forge/miniforge/releases/latest/download/", file)
   inst <- file.path(tempdir(), file)
   .say("info", "download of ", url, " (~90 MB)")
   if (!.download(url, inst, 1e7)) {
      .say("ko", "download of Miniforge failed (no internet access, proxy, firewall?)")
      .say("info", "Download it by hand from https://conda-forge.org/download/ , install it (\"Just Me\"), then run ",
           "canobs_setup(conda = \"<miniforge folder>/", if (os == "Windows") "Scripts/conda.exe" else "bin/conda", "\")")
      stop("Download of Miniforge failed.", call. = FALSE)
   }
   if (dir.exists(path) && length(list.files(path))) {
      stop("The folder ", path, " already exists and is not empty: remove it, or give another conda_dir.", call. = FALSE)
   }
   dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
   .say("info", "installation of Miniforge in ", path, " (1-5 min, no administrator rights needed)")
   if (os == "Windows") {
      .run(inst, c("/InstallationType=JustMe", "/RegisterPython=0", "/AddToPath=0", "/NoShortcuts=1",
                   "/S", paste0("/D=", gsub("/", "\\\\", path))), echo = FALSE)
   } else {
      .run("bash", c(inst, "-b", "-p", path), echo = FALSE)
   }
   conda <- .conda_exe(if (os == "Windows") file.path(path, "Scripts", "conda.exe") else file.path(path, "bin", "conda"))
   if (is.null(conda)) {
      .say("ko", "installation of Miniforge failed (see the log). An antivirus can block it: try again, or install ",
           "Miniforge by hand (https://conda-forge.org/download/).")
      stop("Installation of Miniforge failed.", call. = FALSE)
   }
   conda
}

.conda_version <- function(conda) {
   r <- .run(conda, "--version", echo = FALSE)
   v <- regmatches(r$stdout, regexpr("[0-9]+\\.[0-9]+(\\.[0-9]+)?", r$stdout))
   if (length(v)) v else NA_character_
}

# folder of the environment `envname` (NULL if it does not exist)
.conda_env_dir <- function(conda, envname, env = NULL) {
   r <- .run(conda, c("env", "list", "--json"), echo = FALSE, env = env)
   envs <- tryCatch(unlist(jsonlite::fromJSON(r$stdout)$envs), error = function(e) character(0))
   envs <- gsub("\\\\", "/", envs)
   hit <- envs[basename(envs) == envname]
   if (length(hit)) hit[1] else NULL
}

# CA bundle for conda: the certificates of conda (certifi) + the certificate given by the user (e.g. the one of an
# institution whose network inspects HTTPS), so that the sites not inspected stay verifiable too
.ca_bundle <- function(cert, conda) {
   root <- dirname(dirname(conda))
   base <- c(file.path(root, "Library", "ssl", "cacert.pem"), file.path(root, "ssl", "cacert.pem"),
             Sys.glob(file.path(root, "Lib", "site-packages", "certifi", "cacert.pem")),
             Sys.glob(file.path(root, "lib", "python3*", "site-packages", "certifi", "cacert.pem")))
   base <- base[file.exists(base)]
   out <- file.path(.canobs_config_dir(), "ca_bundle.pem")
   lines <- c(if (length(base)) readLines(base[1], warn = FALSE), "", readLines(cert, warn = FALSE))
   writeLines(lines, out)
   .say("info", "certificates for conda: ", basename(cert), if (length(base)) paste0(" + those of conda (", base[1], ")"),
        " -> ", out)
   normalizePath(out, winslash = "/")
}

# ---- engines ----------------------------------------------------------------------------------------
.find_odm <- function(odm_path = NULL) {
   cand <- c(odm_path, getOption("canobsR.odm_path"), Sys.getenv("ODM_PATH"),
             if (.is_windows()) "C:/ODM/run.bat" else path.expand(c("~/ODM/run.sh", "/opt/ODM/run.sh", "/code/run.sh")))
   cand <- cand[!is.null(cand) & nzchar(cand)]
   hit <- cand[file.exists(cand) & !dir.exists(cand)]
   if (length(hit)) normalizePath(hit[1], winslash = "/") else NULL
}

.odm_version <- function(odm) {
   v <- file.path(dirname(odm), "VERSION")
   if (file.exists(v)) trimws(readLines(v, warn = FALSE)[1]) else "version unknown"
}

#' Install, or check, everything canobsR needs outside R
#'
#' @description
#' Run it once after installing canobsR, and again after installing or updating ODM by hand. An update of canobsR
#' needs nothing more: canobspy, its Python part, is run from the installed package. It can be run again at any
#' time: what is already installed is only checked.
#'
#' Steps, each reported as `[OK]`, `[--]` (optional component absent) or `[!!]` (problem, with what to do):
#' 1. **conda**: the one given in `conda`, else one already installed (Anaconda, Miniconda, Miniforge), else
#'    Miniforge is downloaded and installed in a folder of the user (no administrator rights needed);
#' 2. **Python environment** `envname` with Python, GDAL and AROSICS from conda-forge only (5 to 20 min the first
#'    time; an existing environment of another name is never modified);
#' 3. **canobspy**, the Python part of canobsR, shipped with the R package (same version);
#' 4. **checks**: imports and versions, and AROSICS co-registers two synthetic images with a known shift;
#' 5. **photogrammetry engines** (optional): ODM (and whether it can use an NVIDIA GPU), Metashape;
#' 6. the configuration is saved: the next R sessions use it automatically.
#'
#' The full output, including conda's, is written to a log file (path printed at the start and in
#' [canobs_sitrep()]): send it with any installation problem.
#'
#' @param envname character. Name of the conda environment of canobsR.
#' @param conda character. `"auto"`: the conda used before, else one found on this computer, else Miniforge is
#'   installed. `"miniforge"`: always use a Miniforge installed for canobsR (in `conda_dir`), whatever else is
#'   installed: the most predictable choice if the existing conda is old or misconfigured. Or the path of a conda
#'   executable (`.../Scripts/conda.exe` on Windows, `.../bin/conda` elsewhere).
#' @param conda_dir character. Where to install Miniforge. Default: in the user folder
#'   (`%LOCALAPPDATA%/canobs/miniforge3` on Windows, `~/.local/share/canobs/miniforge3` elsewhere), or
#'   `C:/canobs-miniforge3` if the Windows user folder contains spaces or accents.
#' @param odm_path character. Path of ODM (`run.bat` of the Windows installer of ODM, `run.sh` of a native Linux
#'   installation). Default: option `canobsR.odm_path`, environment variable `ODM_PATH`, `C:/ODM/run.bat`. ODM is
#'   only needed by [generate_mosaics()] with `engine = "odm"`.
#' @param metashape_wheel character. Path of a Metashape Python module (`.whl`) to install in the environment
#'   (see [canobs_install_metashape()], which downloads it). Only needed by `generate_mosaics(engine = "metashape")`.
#' @param reinstall logical. Removes and recreates the Python environment.
#' @param ask logical. Asks before installing Miniforge (default: in interactive sessions).
#' @param ssl_verify character. Certificates used by conda for HTTPS. `"auto"` (default): the certificate store of
#'   the operating system (conda >= 23.9, option `truststore`), which also contains the certificates that the IT of an
#'   institution installs when its network inspects HTTPS (the cause of "CondaSSLError ... certificate verification"
#'   on such networks), then the certificates of conda. Or the path of a CA certificate file (`.pem` or `.crt`, e.g.
#'   given by the IT): it is added to the certificates of conda.
#' @param mirror logical. If conda-forge cannot be downloaded from `conda.anaconda.org` (some institutional networks
#'   block the domains of Anaconda), try the mirror of conda-forge at `repo.prefix.dev` (same packages).
#'
#' @return Invisibly, the configuration (see [canobs_config()]).
#' @export
#'
#' @examples
#' \dontrun{
#' canobsR::canobs_setup()                                  # first installation, or check
#' canobsR::canobs_setup(odm_path = "D:/ODM/run.bat")        # ODM installed elsewhere than C:/ODM
#' canobsR::canobs_setup(conda = "miniforge")               # ignore the conda already installed
#' canobsR::canobs_sitrep()                                 # diagnosis, to send with a bug report
#' }
canobs_setup <- function(envname = "canobs", conda = "auto", conda_dir = NULL, odm_path = NULL,
                         metashape_wheel = NULL, reinstall = FALSE, ask = interactive(), ssl_verify = "auto",
                         mirror = TRUE) {
   dir.create(.canobs_config_dir(), recursive = TRUE, showWarnings = FALSE)
   log <- file.path(.canobs_config_dir(), paste0("setup_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".log"))
   old <- options(canobsR.setup_log = log); on.exit(options(old), add = TRUE)
   t0 <- Sys.time()
   prev <- canobs_config()
   if (is.null(conda_dir)) conda_dir <- .default_conda_dir()
   .say("info", "canobsR ", as.character(utils::packageVersion("canobsR")), " - installation of the Python environment")
   .say("info", R.version.string, ", ", utils::sessionInfo()$running, ", ", Sys.info()[["machine"]])
   .say("info", "log: ", log)

   # 1. conda --------------------------------------------------------------------------------------------
   .say("step", "1/6 conda")
   cbin <- NULL
   if (identical(conda, "miniforge")) {
      cbin <- .conda_exe(file.path(conda_dir, if (.is_windows()) "Scripts/conda.exe" else "bin/conda"))
   } else if (!identical(conda, "auto")) {
      cbin <- .conda_exe(conda)
      if (is.null(cbin)) stop("conda not found at ", conda, call. = FALSE)
   } else {
      cbin <- if (!is.null(prev$conda)) .conda_exe(prev$conda)
      if (is.null(cbin)) cbin <- .find_conda()
   }
   if (is.null(cbin)) {
      .say("no", if (identical(conda, "miniforge")) "no Miniforge for canobsR yet" else "no conda found on this computer")
      if (ask && !isTRUE(utils::askYesNo(paste0("Install Miniforge (conda of conda-forge, ~400 MB on disk) in ", conda_dir, "?"))))
         stop("Installation cancelled. canobs_setup(conda_dir = ...) installs Miniforge elsewhere; ",
              "canobs_setup(conda = ...) uses a conda of your choice.", call. = FALSE)
      cbin <- .install_miniforge(conda_dir)
   }
   cver <- .conda_version(cbin)
   if (is.na(cver)) {
      .say("ko", "conda does not answer: ", cbin, " (see the log)")
      .say("info", "Try canobs_setup(conda = \"miniforge\") to install a separate Miniforge for canobsR.")
      stop("conda does not work.", call. = FALSE)
   }
   .say("ok", "conda ", cver, ": ", cbin)
   if (!.ascii_no_space(cbin))
      .say("ko", "the path of conda contains spaces or accents: some packages fail to install there. If step 2 fails, ",
           "run canobs_setup(conda = \"miniforge\").")
   solver <- if (numeric_version(cver) < "23.10") "--solver=libmamba"
   if (length(solver)) .say("info", "conda < 23.10: the fast solver (libmamba) is requested; updating conda is advised")

   # 2. environment --------------------------------------------------------------------------------------
   .say("step", "2/6 Python environment '", envname, "' (Python, GDAL, AROSICS; conda-forge packages only)")
   # environment variables of conda: certificates (institutional networks), no notices (requests to anaconda.com)
   cenv <- c(CONDA_NUMBER_CHANNEL_NOTICES = "0")
   # a certificate given once is remembered (configuration) for the next runs of canobs_setup()
   if (identical(ssl_verify, "auto") && !is.null(prev$ssl_cert) && file.exists(prev$ssl_cert)) ssl_verify <- prev$ssl_cert
   ssl_cert <- if (!identical(ssl_verify, "auto")) normalizePath(ssl_verify, winslash = "/", mustWork = FALSE)
   if (!identical(ssl_verify, "auto")) {
      if (!file.exists(ssl_verify)) stop("Certificate file not found: ", ssl_verify, call. = FALSE)
      ssl_verify <- .ca_bundle(ssl_verify, cbin)
   }
   ssl_modes <- if (!identical(ssl_verify, "auto")) list(c(CONDA_SSL_VERIFY = ssl_verify))
                else if (numeric_version(cver) >= "23.9") list(c(CONDA_SSL_VERIFY = "truststore"), character(0))
                else list(character(0))
   envdir <- .conda_env_dir(cbin, envname, cenv)
   if (!is.null(envdir) && reinstall) {
      .say("info", "removal of the existing environment (reinstall = TRUE)")
      .run(cbin, c("env", "remove", "-y", "-n", envname), echo = FALSE, env = cenv)
      if (dir.exists(envdir)) unlink(envdir, recursive = TRUE)
      envdir <- NULL
   }
   if (is.null(envdir)) {
      lock <- .lock_file()
      mirror_url <- "https://repo.prefix.dev/conda-forge"
      attempts <- list()
      if (!is.null(lock)) {
         attempts[[length(attempts) + 1]] <- list(what = "tested list of packages, conda-forge (conda.anaconda.org)",
                                                  args = c("create", "-y", "-n", envname, "--file", lock))
         if (isTRUE(mirror)) {
            lock_m <- file.path(tempdir(), basename(lock))
            writeLines(gsub("https://conda.anaconda.org/conda-forge", mirror_url, readLines(lock), fixed = TRUE), lock_m)
            attempts[[length(attempts) + 1]] <- list(what = "tested list of packages, mirror repo.prefix.dev",
                                                     args = c("create", "-y", "-n", envname, "--file", lock_m))
         }
      }
      attempts[[length(attempts) + 1]] <- list(what = "conda-forge, versions resolved by conda (5-20 min, 2-3 GB of memory)",
         args = c("create", "-y", "-n", envname, "--override-channels", "-c", "conda-forge", solver, .canobs_pkgs))
      if (isTRUE(mirror)) attempts[[length(attempts) + 1]] <- list(what = "mirror repo.prefix.dev, versions resolved by conda",
         args = c("create", "-y", "-n", envname, "--override-channels", "-c", mirror_url, solver, .canobs_pkgs))
      if (!is.null(lock)) .say("info", "packages tested for ", .conda_platform(), ": ", sub("^# ", "", readLines(lock, n = 3)[3]))
      .say("info", "download and installation: 3 to 15 min depending on the connection (~0.5 GB, once)...")
      r <- list(status = 1L, stdout = "", stderr = ""); ssl_error <- FALSE
      for (a in attempts) {
         for (m in ssl_modes) {
            .say("info", "try: ", a$what, if (length(m)) paste0(" [certificates: ", m[[1]], "]"))
            r <- .run(cbin, a$args, echo = "conda", env = c(cenv, m))
            txt <- paste(r$stdout, r$stderr)
            if (r$status == 0) break
            ssl_error <- ssl_error || grepl("SSL|certificate", txt, ignore.case = TRUE)
            .run(cbin, c("env", "remove", "-y", "-n", envname), echo = FALSE, env = cenv)
            # an option of conda refused (old conda, truststore missing): next mode; otherwise the mode is not the cause
            if (!grepl("truststore|ssl_verify", txt, ignore.case = TRUE) && !grepl("SSL|certificate", txt, ignore.case = TRUE)) break
         }
         if (r$status == 0) break
         if (length(solver) && grepl("solver", txt, ignore.case = TRUE)) {
            .say("info", "libmamba solver not available: classic solver (slower)")
            r <- .run(cbin, setdiff(a$args, solver), echo = "conda", env = c(cenv, ssl_modes[[1]]))
            if (r$status == 0) break
         }
      }
      envdir <- .conda_env_dir(cbin, envname, cenv)
      if (r$status != 0 || is.null(envdir)) {
         .say("ko", "conda could not create the environment (last lines above, full output in the log).")
         if (ssl_error) {
            .say("info", "SSL / certificate errors: the network of your institution probably inspects HTTPS (its ",
                 "certificate is not known to conda) or blocks the servers of conda-forge. Options:")
            .say("info", "  - ask the IT for the CA certificate of the institution (.pem), then ",
                 "canobs_setup(ssl_verify = \"C:/path/institution_ca.pem\");")
            .say("info", "  - ask the IT to open https://conda.anaconda.org (conda-forge: free and open packages, ",
                 "unlike the Anaconda 'defaults' channel, which canobsR does not use) or https://repo.prefix.dev;")
            .say("info", "  - run canobs_setup() once from another network (the environment then stays installed).")
         } else .say("info", "Frequent causes: no internet / proxy (conda needs https://conda.anaconda.org), antivirus, ",
                     "disk full, path with spaces. canobs_setup(conda = \"miniforge\") avoids problems of an existing conda.")
         stop("Creation of the Python environment failed. Log: ", log, call. = FALSE)
      }
      .say("ok", "environment created")
   } else .say("ok", "environment already there (reinstall = TRUE recreates it)")
   py <- .env_python_of(envdir)
   if (is.null(py)) stop("No Python in the environment ", envdir, ": run canobs_setup(reinstall = TRUE).", call. = FALSE)
   .say("ok", "Python of the environment: ", py)
   .check_python_exe(py)
   pyrun <- function(args, echo = FALSE) .run(py, c("-P", args), echo = echo, env = .env_vars(envdir))

   # 3. canobspy ----------------------------------------------------------------------------------------
   .say("step", "3/6 canobspy (Python part of canobsR)")
   .say("ok", "used directly from the R package (always the same version as canobsR): ",
        normalizePath(system.file("python", package = "canobsR"), winslash = "/"))
   if (!is.null(metashape_wheel)) {
      if (!file.exists(metashape_wheel)) stop("File not found: ", metashape_wheel, call. = FALSE)
      .say("info", "installation of the Metashape module: ", basename(metashape_wheel))
      r <- pyrun(c("-m", "pip", "install", "--upgrade", "--disable-pip-version-check", "--no-input",
                   normalizePath(metashape_wheel, winslash = "/")))
      if (r$status != 0) .say("ko", "pip could not install ", basename(metashape_wheel), " (see the log)")
   }

   # 4. checks -------------------------------------------------------------------------------------------
   .say("step", "4/6 checks")
   r <- pyrun(c("-m", "canobspy", "info"))
   v <- tryCatch(jsonlite::fromJSON(utils::tail(strsplit(r$stdout, "\n")[[1]], 1)), error = function(e) NULL)
   if (is.null(v)) {
      .say("ko", "canobspy cannot be imported:"); message(r$stderr)
      stop("The Python environment does not work: canobs_setup(reinstall = TRUE). Log: ", log, call. = FALSE)
   }
   bad <- FALSE
   for (k in c("python", "canobspy", "numpy", "gdal", "arosics")) {
      if (is.null(v[[k]])) { .say("ko", k, ": ", v[[paste0(k, "_error")]]); bad <- TRUE } else .say("ok", k, " ", v[[k]])
   }
   if (bad) stop("Packages missing in the environment: canobs_setup(reinstall = TRUE). Log: ", log, call. = FALSE)
   .say("info", "AROSICS test: co-registration of two synthetic images with a known shift...")
   r <- pyrun(c("-m", "canobspy", "selftest"))
   st <- tryCatch(jsonlite::fromJSON(utils::tail(strsplit(r$stdout, "\n")[[1]], 1)), error = function(e) NULL)
   if (isTRUE(st$ok)) {
      .say("ok", "AROSICS: image shifted by (", paste(st$expected_px, collapse = ", "), ") px, correction found (",
           paste(st$found_px, collapse = ", "), ") px, ", st$local_points, " local tie points, ", st$seconds, " s")
   } else {
      .say("ko", "AROSICS test failed: ", if (!is.null(st$error)) st$error else paste(utils::tail(strsplit(r$stderr, "\n")[[1]], 3), collapse = " "))
      .say("info", "The installation can still be used for the mosaics; send the log to the developers.")
   }

   # 5. engines ------------------------------------------------------------------------------------------
   .say("step", "5/6 photogrammetry engines (optional)")
   odm <- .find_odm(if (!is.null(odm_path)) odm_path else prev$odm_path)
   if (!is.null(odm_path) && is.null(odm)) .say("ko", "ODM not found at ", odm_path)
   if (is.null(odm) && .is_windows() && ask &&
       isTRUE(utils::askYesNo(paste0("ODM (default photogrammetry engine of canobsR) is not installed. Install ODM ",
                                     .odm_tested, " in C:/ODM now (download of 245 MB, 5-10 min)?")))) {
      odm <- tryCatch(.install_odm("C:/ODM", .odm_tested), error = function(e) { .say("ko", conditionMessage(e)); NULL })
   }
   gpu <- if (is.null(odm)) .odm_missing_message() else .odm_report(odm, py, envdir)
   .metashape_report(v)

   # 6. configuration ------------------------------------------------------------------------------------
   .say("step", "6/6 configuration")
   cfg <- list(conda = cbin, envname = envname, envdir = envdir, python = py, odm_path = odm, versions = v,
               ssl_cert = ssl_cert,
               selftest = st, canobsR = as.character(utils::packageVersion("canobsR")), date = format(Sys.time()),
               log = log)
   saveRDS(cfg, .canobs_config_file())
   .say("ok", "saved in ", .canobs_config_file())

   # summary: what is left to do (the messages of step 5 are easy to miss in a long output)
   todo <- character(0)
   if (!isTRUE(st$ok)) todo <- c(todo, "AROSICS test failed (step 4): send the log to the developers")
   if (is.null(odm)) {
      todo <- c(todo, if (.is_windows()) "install ODM, needed to make mosaics:   canobsR::canobs_install_odm()"
                      else if (Sys.info()[["sysname"]] == "Linux" && !is.na(.ubuntu_base()$version))
                         "install ODM, needed to make mosaics (compiled here, 1-2 h):   canobsR::canobs_install_odm()"
                      else "ODM, needed to make mosaics, runs with docker: generate_mosaics(..., odm_runner = \"docker\")")
   } else if (identical(gpu$status, "dummy_present")) {
      todo <- c(todo, paste0("ODM will not use the GPU: rename ", gpu$path, " to nvcuda.dll.odm_dummy (as administrator)"))
   }
   if (is.null(v$metashape)) todo <- c(todo, "optional, only for engine = \"metashape\":   canobsR::canobs_install_metashape()")
   else if (!isTRUE(v$metashape_activated)) todo <- c(todo, paste0("Metashape module installed but NO ACTIVATED LICENCE: ",
                                                                   "canobsR::canobs_activate_metashape(\"<licence key>\")"))
   bar <- strrep("-", 100)
   message("\n", bar)
   message(" canobsR: Python environment ready in ", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), " min.")
   if (length(todo)) {
      message(" Still to do:")
      for (k in seq_along(todo)) message("   ", k, ". ", todo[k])
   } else message(" Nothing left to do: canobsR is ready.")
   message(" Diagnosis at any time: canobsR::canobs_sitrep()     Log: ", log)
   message(bar)
   if (!is.null(log)) cat(" Still to do:", todo, sep = "\n", file = log, append = TRUE)
   invisible(cfg)
}

# ---- Metashape ----------------------------------------------------------------------------------------
# Python module of Metashape (standalone, needs a Metashape Professional 2.x licence activated on the computer).
# From 2.3, the wheels support Python 3.9-3.13; up to 2.2, Python <= 3.11 only on Windows (not the 3.12 of canobsR).
.metashape_tested <- "2.3.2"

.metashape_wheel_url <- function(version) {
   if (numeric_version(version) < "2.3")
      stop("Metashape modules before 2.3 do not support Python 3.12 (environment of canobsR) on Windows: use ",
           "version >= 2.3 (a Metashape 2.x licence works with all 2.x versions).", call. = FALSE)
   tags <- "cp39.cp310.cp311.cp312.cp313"
   plat <- switch(Sys.info()[["sysname"]],
      Windows = "none-win_amd64", Darwin = "abi3-macosx_11_0_universal2.macosx_10_13_x86_64", "abi3-linux_x86_64")
   sprintf("https://download.agisoft.com/metashape-%s-%s-%s.whl", version, tags, plat)
}

.metashape_report <- function(v) {
   if (is.null(v$metashape)) {
      .say("no", "Metashape module not installed: only needed by generate_mosaics(engine = \"metashape\") ",
           "(canobsR::canobs_install_metashape())")
   } else if (isTRUE(v$metashape_activated)) {
      .say("ok", "Metashape module ", v$metashape, ", licence activated")
   } else {
      .say("ko", "Metashape module ", v$metashape, " installed, but NO ACTIVATED LICENCE: generate_mosaics(engine = ",
           "\"metashape\") will not work. With a Metashape Professional 2.x licence key: ",
           "canobsR::canobs_activate_metashape(\"<licence key>\")")
   }
}

#' Install the Python module of Agisoft Metashape
#'
#' @description
#' Only needed by `generate_mosaics(engine = "metashape")`. Downloads the Python module of Metashape (a `.whl` file of
#' <https://www.agisoft.com/downloads/installer/>), installs it in the Python environment of canobsR and checks
#' that a licence is activated. The module needs a **Metashape Professional 2.x licence activated on the computer**
#' (in the Metashape application: *Help > Activate product*); a 2.x licence works with every 2.x version, so the
#' module can be more recent than the installed application.
#'
#' Modules before 2.3 do not support the Python 3.12 of canobsR on Windows.
#'
#' @param version character. Version of the module. Default: the version tested with canobsR.
#' @param wheel character. Instead of `version`: path or URL of a `.whl` file already downloaded.
#' @return Invisibly, the version of the installed module.
#' @export
#' @examples
#' \dontrun{
#' canobsR::canobs_install_metashape()
#' canobsR::canobs_install_metashape(wheel = "D:/downloads/metashape-2.3.2-cp39.cp310.cp311.cp312.cp313-none-win_amd64.whl")
#' }
canobs_install_metashape <- function(version = .metashape_tested, wheel = NULL) {
   cfg <- canobs_config()
   if (is.null(cfg)) stop("Run canobsR::canobs_setup() first.", call. = FALSE)
   old <- options(canobsR.setup_log = cfg$log); on.exit(options(old), add = TRUE)
   if (is.null(wheel)) wheel <- .metashape_wheel_url(version)
   if (grepl("^https?://", wheel)) {
      dest <- file.path(tempdir(), basename(wheel))
      .say("info", "download of ", wheel, " (~150 MB)...")
      # download.agisoft.com is an alias of this Amazon S3 bucket (older download links of Agisoft)
      mirror <- sub("^https://download\\.agisoft\\.com/", "https://s3-eu-west-1.amazonaws.com/download.agisoft.com/", wheel)
      if (!.download(unique(c(wheel, mirror)), dest, 1e7)) {
         .say("ko", "agisoft.com cannot be reached from R on this computer (network filter, proxy?).")
         .say("info", "1. open https://www.agisoft.com/downloads/installer/ in your web browser, section of version ",
              version, ", 'Python 3 Module', your system;")
         .say("info", "2. then: canobsR::canobs_install_metashape(wheel = \"<path of the downloaded .whl file>\")")
         stop("Download of the Metashape module failed.", call. = FALSE)
      }
      wheel <- dest
   }
   if (!file.exists(wheel)) stop("File not found: ", wheel, call. = FALSE)
   .say("info", "installation of ", basename(wheel), " in the environment ", cfg$envname)
   r <- .run(cfg$python, c("-m", "pip", "install", "--upgrade", "--disable-pip-version-check", "--no-input",
                           normalizePath(wheel, winslash = "/")), env = .env_vars(cfg$envdir), echo = FALSE)
   if (r$status != 0) {
      .say("ko", "pip could not install ", basename(wheel), ": ", utils::tail(strsplit(r$stderr, "\n")[[1]], 1))
      stop("Installation of the Metashape module failed (see the log: ", cfg$log, ").", call. = FALSE)
   }
   r <- .canobs_python(c("-m", "canobspy", "info"), echo = FALSE)
   v <- tryCatch(jsonlite::fromJSON(utils::tail(strsplit(r$stdout, "\n")[[1]], 1)), error = function(e) list())
   .metashape_report(v)
   cfg$versions <- v
   saveRDS(cfg, .canobs_config_file())
   if (!isTRUE(v$metashape_activated)) .box(c(
      paste0("Metashape module ", v$metashape, " installed, but NO LICENCE IS ACTIVATED on this computer."),
      "generate_mosaics(engine = \"metashape\") will not work until then (engine = \"odm\", the default, does not need it).",
      "With a Metashape Professional 2.x licence key:   canobsR::canobs_activate_metashape(\"XXXXX-XXXXX-XXXXX-XXXXX-XXXXX\")",
      "With a licence server (floating licence):        canobsR::canobs_activate_metashape(server = \"27000@my-server\")"))
   invisible(v$metashape)
}

#' Activate the Metashape licence for canobsR
#'
#' @description
#' Activates Agisoft Metashape Professional on this computer, so that `generate_mosaics(engine = "metashape")` can
#' use the Python module installed by [canobs_install_metashape()]:
#' * with a licence key (node-locked licence): the key is sent to the activation server of Agisoft (internet access
#'   to agisoft.com needed); the activation is the same as in the Metashape application (*Help > Activate product*)
#'   and is shared with it. The key is not stored by canobsR;
#' * with a licence server (floating licence): its address is recorded in the configuration of canobsR and given to
#'   Metashape (environment variable `agisoft_LICENSE`) each time canobsR runs it.
#'
#' A Metashape 2.x licence works with every 2.x version. To free a node-locked licence (e.g. before moving it to
#' another computer), deactivate it in the Metashape application.
#'
#' @param key character. Licence key (`XXXXX-XXXXX-XXXXX-XXXXX-XXXXX`).
#' @param server character. Instead of `key`: licence server, as `port@host` (e.g. `"27000@licences.my-lab.fr"`).
#' @return Invisibly, TRUE if a licence is usable.
#' @export
#' @examples
#' \dontrun{
#' canobsR::canobs_activate_metashape("XXXXX-XXXXX-XXXXX-XXXXX-XXXXX")
#' canobsR::canobs_activate_metashape(server = "27000@licences.my-lab.fr")
#' }
canobs_activate_metashape <- function(key = NULL, server = NULL) {
   cfg <- canobs_config()
   if (is.null(cfg)) stop("Run canobsR::canobs_setup() first.", call. = FALSE)
   if (is.null(cfg$versions$metashape)) stop("Install the Metashape module first: canobsR::canobs_install_metashape()", call. = FALSE)
   if (is.null(key) == is.null(server)) stop("Give either key or server.", call. = FALSE)
   old <- options(canobsR.setup_log = cfg$log); on.exit(options(old), add = TRUE)
   if (!is.null(server)) {
      cfg$metashape_server <- server
      saveRDS(cfg, .canobs_config_file())
      .say("info", "licence server recorded: ", server)
   } else {
      key <- trimws(key)
      .say("info", "activation of Metashape with the key ", substr(key, 1, 5), "-... (internet access to agisoft.com needed)")
      r <- .canobs_python(c("-m", "canobspy", "metashape-activate", key), echo = FALSE)
      a <- tryCatch(jsonlite::fromJSON(utils::tail(strsplit(r$stdout, "\n")[[1]], 1)),
                    error = function(e) list(ok = FALSE, message = paste(utils::tail(c(strsplit(r$stdout, "\n")[[1]],
                                                                                         strsplit(r$stderr, "\n")[[1]]), 3), collapse = " ")))
      if (!isTRUE(a$ok)) .say("ko", "activation failed: ", a$message, ". Check the key, the internet access to agisoft.com ",
                              "(network filter?), or activate it in the Metashape application (Help > Activate product).")
   }
   r <- .canobs_python(c("-m", "canobspy", "info"), echo = FALSE)
   v <- tryCatch(jsonlite::fromJSON(utils::tail(strsplit(r$stdout, "\n")[[1]], 1)), error = function(e) list())
   cfg <- canobs_config(); cfg$versions <- v; saveRDS(cfg, .canobs_config_file())
   .metashape_report(v)
   invisible(isTRUE(v$metashape_activated))
}

# framed message, impossible to miss
.box <- function(lines) {
   bar <- strrep("!", 100)
   message("\n", bar, "\n", paste0(" ", lines, collapse = "\n"), "\n", bar)
   log <- getOption("canobsR.setup_log")
   if (!is.null(log)) cat(lines, sep = "\n", file = log, append = TRUE)
}

# ---- ODM ----------------------------------------------------------------------------------------------
.odm_tested <- "3.6.2"      # version of ODM used for the tests and defaults of canobsR (11/2026)

.odm_missing_message <- function() {
   .say("no", "ODM not found. It is the default photogrammetry engine: generate_mosaics() needs it to make mosaics.")
   if (.is_windows()) {
      .say("info", "To install it (no administrator rights needed):")
      .say("info", "   canobsR::canobs_install_odm()            # ODM ", .odm_tested, " in C:/ODM, found automatically afterwards")
      .say("info", "Already installed elsewhere?  canobsR::canobs_setup(odm_path = \"D:/ODM/run.bat\")")
   } else if (Sys.info()[["sysname"]] == "Linux" && !is.na(.ubuntu_base()$version)) {
      .say("info", "To install it (compiled on this computer: 1-2 h, administrator password):")
      .say("info", "   canobsR::canobs_install_odm()            # ODM ", .odm_tested, " in ~/ODM, found automatically afterwards")
      .say("info", "Already installed elsewhere?  canobsR::canobs_setup(odm_path = \"<ODM folder>/run.sh\")")
   } else {
      .say("info", "On this system, ODM runs with docker: generate_mosaics(..., odm_runner = \"docker\")",
           if (nzchar(Sys.which("docker"))) " (docker is installed)" else " (install docker first: https://docs.docker.com/get-docker/)")
      .say("info", "Already installed natively?  canobsR::canobs_setup(odm_path = \"<ODM folder>/run.sh\")")
   }
   invisible(list(status = "no_odm"))
}

# version, then (Windows) whether OpenMVS can use the NVIDIA GPU; renames ODM's dummy nvcuda.dll if needed
.odm_report <- function(odm, py, envdir) {
   .say("ok", "ODM ", .odm_version(odm), ": ", odm)
   if (!.is_windows()) {
      if (!grepl("\\.sh$", odm)) return(invisible(NULL))
      t <- tryCatch(.canobs_python(c("-c", sprintf(paste0(
              "import json; from canobspy.timesift_odm import odm_selftest; print(json.dumps(odm_selftest(r'%s')))"), odm)),
              python = py, envdir = envdir, echo = FALSE), error = function(e) NULL)
      t <- tryCatch(jsonlite::fromJSON(utils::tail(strsplit(t$stdout, "\n")[[1]], 1)), error = function(e) NULL)
      if (isTRUE(t$ok)) .say("ok", "ODM starts (run.sh --version: ", t$versions$odm, ")")
      else if (isFALSE(t$ok)) {
         .say("ko", "ODM DOES NOT START (", .nz(t$meaning, ""), "): generate_mosaics(engine = \"odm\") will fail.")
         if (nzchar(.nz(t$output, ""))) message("     ", paste(utils::tail(strsplit(t$output, "\n")[[1]], 5), collapse = "\n     "))
         message("     If ODM was compiled by canobs_install_odm(): canobs_install_odm(reinstall = TRUE). Known problems: ",
                 .doc_url("articles/Known-issues.html"))
      }
      gpu <- nzchar(Sys.which("nvidia-smi"))
      dpc <- file.path(dirname(odm), "SuperBuild", "install", "bin", "DensifyPointCloud")
      # OpenMVS compiled with CUDA: DensifyPointCloud is linked to the CUDA libraries
      ldd <- if (file.exists(dpc) && nzchar(Sys.which("ldd")))
         tryCatch(suppressWarnings(system2("ldd", dpc, stdout = TRUE, stderr = TRUE)), error = function(e) character()) else character()
      cuda <- any(grepl("libcuda|libcudart", ldd))
      if (gpu && length(ldd) && !cuda)
         .say("no", "NVIDIA GPU present, but ODM was compiled without CUDA: the dense matching runs on the processor ",
              "(about 4 x slower per date). Install the CUDA toolkit, then canobs_install_odm(reinstall = TRUE).")
      else if (cuda) .say("ok", "OpenMVS of ODM compiled with CUDA (dense matching on the NVIDIA GPU)")
      return(invisible(t))
   }
   # does ODM start? (its own Python imports numpy, OpenCV and GDAL; a few seconds)
   t <- tryCatch(.canobs_python(c("-c", sprintf(paste0(
           "import json; from canobspy.timesift_odm import odm_selftest; print(json.dumps(odm_selftest(r'%s')))"), odm)),
           python = py, envdir = envdir, echo = FALSE), error = function(e) NULL)
   t <- tryCatch(jsonlite::fromJSON(utils::tail(strsplit(t$stdout, "\n")[[1]], 1)), error = function(e) NULL)
   vc <- .vc_runtime_version()
   vc_old <- !is.na(vc) && utils::compareVersion(sub("^v", "", vc), "14.40") < 0
   vc_url <- "https://learn.microsoft.com/cpp/windows/latest-supported-vc-redist"
   if (isTRUE(t$ok)) {
      .say("ok", "ODM starts (its Python ", t$versions$python, ", numpy ", t$versions$numpy, ", OpenCV ",
           t$versions$opencv, ", GDAL ", t$versions$gdal, ")")
   } else if (isFALSE(t$ok)) {
      .say("ko", "ODM DOES NOT START on this computer",
           if (!is.null(t$code)) paste0(" (exit code ", t$code, if (nzchar(.nz(t$meaning, ""))) paste0(": ", t$meaning), ")")
           else paste0(" (", t$meaning, ")"), ": generate_mosaics(engine = \"odm\") will fail.")
      if (nzchar(.nz(t$output, ""))) message("     ", paste(utils::tail(strsplit(t$output, "\n")[[1]], 3), collapse = "\n     "))
   }
   # folders of another Python in the search path of ODM's Python: the usual cause of its crash at start
   .odm_foreign_python(t, failed = isFALSE(t$ok))
   if (isFALSE(t$ok) && length(t$foreign_paths) == 0)
      message("     What to try, in this order:\n",
              if (vc_old) paste0("     - install the latest Microsoft Visual C++ Redistributable x64 (installed: ", vc,
                                 "; administrator rights): ", vc_url, ";\n"),
              "     - remove the variables PYTHONHOME / PYTHONPATH of Windows if they are set (Windows settings > ",
              "Environment variables);\n",
              "     - install ODM again (canobsR::canobs_install_odm()), check that the antivirus did not quarantine ",
              "files of C:/ODM;\n",
              "     then canobsR::canobs_sitrep() again. Known problems: ", .doc_url("articles/Known-issues.html"))
   if (!isFALSE(t$ok) && vc_old)
      .say("ko", "Microsoft Visual C++ runtime ", vc, " is old: if ODM crashes (access violation), install the latest ",
           "(administrator rights): ", vc_url)
   g <- tryCatch(.canobs_python(c("-c", sprintf(paste0(
           "import json; from canobspy.timesift_odm import check_odm_gpu; ",
           "print(json.dumps(check_odm_gpu(r'%s', fix=True)))"), odm)), python = py, envdir = envdir, echo = FALSE),
           error = function(e) NULL)
   g <- tryCatch(jsonlite::fromJSON(utils::tail(strsplit(g$stdout, "\n")[[1]], 1)), error = function(e) list(status = "error"))
   msg <- switch(g$status,
      renamed = c("ok", "NVIDIA GPU: ODM's dummy nvcuda.dll renamed, dense matching will use the GPU"),
      no_dummy = c("ok", "NVIDIA GPU: usable by ODM"),
      no_nvidia_driver = c("no", "no NVIDIA GPU: ODM will compute on the processor (dense matching 3-4 x slower, fine for tests)"),
      dummy_present = c("ko", paste0("ODM's dummy nvcuda.dll hides the NVIDIA driver and could not be renamed: rename ",
                                     g$path, " to nvcuda.dll.odm_dummy (administrator rights)")),
      c("ko", "GPU check of ODM failed (see the log)"))
   .say(msg[1], msg[2])
   invisible(g)
}

# ODM's Python must not use the files of another Python installed on the computer (same version, e.g. 3.12 from
# python.org): its _ctypes.pyd makes ODM crash at start (0xC0000005). They come in through the registry key
# PythonPath that the installer of python.org writes, and that every Python of that version reads.
.odm_foreign_python <- function(t, failed) {
   fp <- unlist(t$foreign_paths)
   if (!length(fp)) return(invisible(FALSE))
   .say(if (failed) "ko" else "no", "ODM's Python ", if (failed) "probably crashes because it " else "", "uses ",
        "folders of ANOTHER Python installed on this computer:\n       ", paste(fp, collapse = "\n       "))
   reg <- t$registry
   keys <- character()
   if (length(reg) && NROW(reg)) {
      reg <- as.data.frame(reg)
      norm <- function(x) tolower(gsub("[\\\\/]+$", "", gsub("/", "\\\\", x)))
      hit <- vapply(reg$paths, function(p) any(norm(unlist(p)) %in% norm(fp)), logical(1))
      keys <- reg$key[hit]
   }
   if (length(keys)) {
      message("     They are added by the Windows registry key", if (length(keys) > 1) "s", " ", paste(keys, collapse = ", "),
              ",\n     written by the installer of python.org and read by every Python of that version, ODM's included.\n",
              "     Fix (that other Python keeps working: it does not need this key). In a command prompt (cmd)",
              if (any(startsWith(keys, "HKLM"))) " run as administrator" else "", ":")
      for (k in keys)
         message('       reg export "', k, '" "%USERPROFILE%\\canobs_backup_', sub("\\\\.*", "", k), '_PythonPath.reg" /y\n',
                 '       reg delete "', k, '" /f')
      message("     (to undo: double-click the .reg file in your user folder). Or uninstall that other Python if you do ",
              "not use it. Then canobsR::canobs_sitrep() again.\n     Details: ", .doc_url("articles/Known-issues.html"))
   } else {
      message("     Check the variables PYTHONPATH / PYTHONHOME of Windows (Windows settings > Environment variables), ",
              "or uninstall that other Python if you do not use it. Then canobsR::canobs_sitrep() again.")
   }
   invisible(TRUE)
}

# Windows: version of the Microsoft Visual C++ 2015-2022 runtime x64 ("v14.44.35211.00"), NA if not found
.vc_runtime_version <- function() {
   if (!.is_windows()) return(NA_character_)
   for (h in c("HLM")) {
      v <- tryCatch(utils::readRegistry("SOFTWARE\\Microsoft\\VisualStudio\\14.0\\VC\\Runtimes\\x64", h, view = "64-bit")$Version,
                    error = function(e) NULL)
      if (!is.null(v)) return(v)
   }
   NA_character_
}

.install_odm <- function(dir, version) {
   dir <- gsub("\\\\", "/", dir)
   if (!.ascii_no_space(dir)) stop("ODM does not work in a folder with spaces or accents: choose another dir.", call. = FALSE)
   run <- file.path(dir, "run.bat")
   url <- sprintf("https://github.com/OpenDroneMap/ODM/releases/download/v%s/ODM_Setup_%s.exe", version, version)
   inst <- file.path(tempdir(), basename(url))
   .say("info", "download of ", url, " (245 MB)...")
   if (!.download(url, inst, 1e8))
      stop("Download of ODM failed (internet, proxy?). Download ", url, " by hand, install it in ", dir,
           ", then run canobsR::canobs_setup().", call. = FALSE)
   .say("info", "installation of ODM ", version, " in ", dir, " (5-10 min). If Windows asks for permission to install ",
        "Microsoft Visual C++ libraries, accept.")
   ilog <- file.path(.canobs_config_dir(), paste0("odm_install_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".log"))
   r <- .run(inst, c("/VERYSILENT", "/SUPPRESSMSGBOXES", "/NORESTART", "/SP-", "/CURRENTUSER",
                     paste0("/DIR=", gsub("/", "\\\\", dir)), paste0("/LOG=", gsub("/", "\\\\", ilog))), echo = FALSE)
   unlink(inst)
   if (!file.exists(run))
      stop("Installation of ODM failed (exit status ", r$status, "; installer log: ", ilog, "). An antivirus can block ",
           "it: install ", url, " by hand in ", dir, ", then run canobsR::canobs_setup().", call. = FALSE)
   .say("ok", "ODM installed in ", dir)
   normalizePath(run, winslash = "/")
}

#' Install OpenDroneMap
#'
#' @description
#' Installs [OpenDroneMap](https://opendronemap.org) (ODM), the default photogrammetry engine of canobsR, records it
#' in the configuration of canobsR and checks that it starts.
#'
#' * **Windows**: downloads the installer of ODM and installs it without administrator rights (a few minutes), then
#'   checks whether ODM can use the NVIDIA GPU (see [canobs_setup()]).
#' * **Linux** (Ubuntu 20.04, 21.04 or 24.04, as ODM supports): downloads the source of ODM and compiles it with its
#'   script `configure.sh`, which installs system libraries with `sudo` (administrator password) and takes **1 to 2
#'   hours**. From R in a terminal, the password is asked; in RStudio, where it cannot be, the function prints the
#'   command to run in a terminal; run `canobs_install_odm()` again afterwards to record ODM. The dense matching
#'   uses the NVIDIA GPU only if the CUDA toolkit was installed before (`/usr/local/cuda`); otherwise ODM computes
#'   on the processor (3-4 times slower for this step). Other distributions: use docker
#'   (`generate_mosaics(..., odm_runner = "docker")`).
#' * **macOS**: ODM runs with docker; this function only says so.
#'
#' @param dir character. Installation folder (no spaces or accents). Default `C:/ODM` on Windows (the folder of the
#'   installer), `~/ODM` on Linux.
#' @param version character. Version of ODM. Default: the version used to test and set the defaults of canobsR.
#'   `"latest"` for the latest release.
#' @param reinstall logical. Installs even if ODM is already in `dir`.
#' @return Invisibly, the path of `run.bat` (Windows) or `run.sh` (Linux), NULL if ODM is not installed yet.
#' @export
#' @examples
#' \dontrun{
#' canobsR::canobs_install_odm()
#' }
canobs_install_odm <- function(dir = NULL, version = .odm_tested, reinstall = FALSE) {
   linux <- Sys.info()[["sysname"]] == "Linux"
   if (!.is_windows() && !linux) {
      .odm_missing_message()
      return(invisible(NULL))
   }
   cfg <- canobs_config()
   if (is.null(cfg)) stop("Run canobsR::canobs_setup() first.", call. = FALSE)
   old <- options(canobsR.setup_log = cfg$log); on.exit(options(old), add = TRUE)
   if (identical(version, "latest")) {
      rel <- tryCatch(jsonlite::fromJSON("https://api.github.com/repos/OpenDroneMap/ODM/releases/latest")$tag_name,
                      error = function(e) NULL)
      version <- if (is.null(rel)) .odm_tested else sub("^v", "", rel)
   }
   if (is.null(dir)) dir <- if (linux) "~/ODM" else "C:/ODM"
   if (linux) {
      run <- .install_odm_linux(path.expand(dir), version, reinstall, cfg$log)
      if (is.null(run)) return(invisible(NULL))
   } else {
      run <- file.path(dir, "run.bat")
      if (file.exists(run) && !reinstall) {
         .say("ok", "ODM ", .odm_version(run), " already installed in ", dir, " (reinstall = TRUE to install it again)")
      } else run <- .install_odm(dir, version)
   }
   run <- normalizePath(run, winslash = "/")
   .odm_report(run, cfg$python, cfg$envdir)
   cfg$odm_path <- run
   saveRDS(cfg, .canobs_config_file())
   .say("ok", "ODM recorded in the configuration of canobsR: generate_mosaics() will find it.")
   invisible(run)
}

# Ubuntu version of this Linux, also for the systems built on Ubuntu (Linux Mint, Pop!_OS...: UBUNTU_CODENAME),
# if ODM compiles on it: list(version = "24.04" or NA, derivative, name)
.ubuntu_base <- function(file = "/etc/os-release") {
   os <- tryCatch(utils::read.table(file, sep = "=", col.names = c("k", "v"), quote = "\"", stringsAsFactors = FALSE,
                                    comment.char = ""), error = function(e) NULL)
   os <- if (is.null(os)) list() else stats::setNames(as.list(os$v), os$k)
   name <- if (length(os$PRETTY_NAME)) os$PRETTY_NAME else "unknown system"
   ok <- c(focal = "20.04", hirsute = "21.04", noble = "24.04")
   if (identical(os$ID, "ubuntu"))
      return(list(version = if (isTRUE(os$VERSION_ID %in% ok)) os$VERSION_ID else NA_character_,
                  derivative = FALSE, name = name))
   code <- if (length(os$UBUNTU_CODENAME)) os$UBUNTU_CODENAME else ""
   list(version = if (code %in% names(ok)) unname(ok[code]) else NA_character_, derivative = TRUE, name = name)
}

# Download addresses of the SuperBuild of ODM that no longer work, replaced by the same version elsewhere
# (ODM 3.6.2: ceres-solver.org no longer serves ceres-solver-2.0.0.tar.gz, 404 since 2026)
.odm_url_fixes <- c("http://ceres-solver.org/ceres-solver-2.0.0.tar.gz" =
                       "https://github.com/ceres-solver/ceres-solver/archive/refs/tags/2.0.0.tar.gz")
.odm_source_fixes <- function(dir) {
   for (f in list.files(file.path(dir, "SuperBuild", "cmake"), "^External-.*\\.cmake$", full.names = TRUE)) {
      x <- readLines(f, warn = FALSE)
      y <- x
      for (old in names(.odm_url_fixes)) y <- gsub(old, .odm_url_fixes[[old]], y, fixed = TRUE)
      if (!identical(x, y)) {
         writeLines(y, f)
         .say("info", "address of a source of ODM that no longer works replaced in ", basename(f))
      }
   }
}

# Linux: ODM compiled from its source with configure.sh (Ubuntu 20.04 / 21.04 / 24.04, sudo, 1-2 h).
# Returns the path of run.sh, or NULL (with the command to run in a terminal) when it cannot be done from here.
.install_odm_linux <- function(dir, version, reinstall, log) {
   run <- file.path(dir, "run.sh")
   # finished: the last program of the SuperBuild (OpenMVS) and the Python modules, installed after it
   built <- function() file.exists(run) &&
      length(Sys.glob(file.path(dir, "SuperBuild", "install", "bin", "DensifyPointCloud*"))) > 0 &&
      length(Sys.glob(file.path(dir, "venv", "lib", "python3*", "site-packages", "vmem*"))) > 0
   if (built() && !reinstall) {
      .say("ok", "ODM ", .odm_version(run), " already installed in ", dir, " (reinstall = TRUE to install it again)")
      return(run)
   }
   if (file.exists(file.path(dir, "configure.sh")) && dir.exists(file.path(dir, "SuperBuild", "build")))
      .say("info", "the compilation of ODM in ", dir, " is not finished: it is resumed (what is compiled is kept)")
   ub <- .ubuntu_base()
   if (is.na(ub$version)) {
      .say("ko", "ODM compiles natively on Ubuntu 20.04, 21.04 or 24.04, and on the systems built on them (Linux Mint ",
           "20 and 22, Pop!_OS...) only (this computer: ", ub$name, "). Use docker instead: ",
           "https://docs.docker.com/engine/install/, then generate_mosaics(..., odm_runner = \"docker\").")
      return(NULL)
   }
   if (!.ascii_no_space(dir)) stop("ODM does not work in a folder with spaces or accents: choose another dir.", call. = FALSE)
   if (!nzchar(Sys.which("git"))) {
      .say("ko", "git is needed to download ODM. In a terminal: sudo apt install -y git   then canobs_install_odm() again.")
      return(NULL)
   }
   if (!file.exists(file.path(dir, "configure.sh"))) {
      if (dir.exists(dir) && length(list.files(dir, all.files = TRUE, no.. = TRUE)))
         stop(dir, " exists and is not ODM: choose another dir.", call. = FALSE)
      .say("info", "download of the source of ODM ", version, " in ", dir, "...")
      st <- system2("git", c("-c", "advice.detachedHead=false", "clone", "--quiet", "--depth", "1", "--branch", paste0("v", version),
                             "https://github.com/OpenDroneMap/ODM", shQuote(dir)))
      if (st != 0 || !file.exists(file.path(dir, "configure.sh")))
         stop("Download of ODM failed (internet, proxy?): git clone https://github.com/OpenDroneMap/ODM", call. = FALSE)
      writeLines(c("ODM downloaded by canobsR::canobs_install_odm()", format(Sys.time())),
                 file.path(dir, ".canobsR_installed"))
   }
   # system built on Ubuntu (Linux Mint...): same packages, but the script of ODM checks the version with
   # 'lsb_release -r', which gives the version of the derivative (22.3): a small lsb_release gives it the Ubuntu one
   shim <- ""
   if (ub$derivative) {
      sd <- file.path(dir, ".canobs_lsb")
      dir.create(sd, showWarnings = FALSE)
      writeLines(c("#!/bin/sh",
                   "# written by canobsR: the Ubuntu version this system is built on, for configure.sh of ODM",
                   paste0('case "$*" in *s*) echo "', ub$version, '" ;; *) printf "Release:\\t', ub$version,
                          '\\n" ;; esac')),
                 file.path(sd, "lsb_release"))
      Sys.chmod(file.path(sd, "lsb_release"), "755")
      shim <- paste0("PATH=", shQuote(sd), ":$PATH ")
      .say("info", ub$name, " is built on Ubuntu ", ub$version, ": ODM is compiled as for Ubuntu ", ub$version, ".")
   }
   .odm_source_fixes(dir)
   # CUDA toolkit: OpenMVS is compiled with CUDA (dense matching on the NVIDIA GPU) only if nvcc is found
   if (file.exists("/usr/local/cuda/bin/nvcc")) {
      shim <- if (nzchar(shim)) sub("^PATH=(\\S+):", "PATH=\\1:/usr/local/cuda/bin:", shim) else "PATH=/usr/local/cuda/bin:$PATH "
      .say("info", "CUDA toolkit found (/usr/local/cuda): OpenMVS is compiled for the NVIDIA GPU")
   } else if (nzchar(Sys.which("nvidia-smi"))) {
      .say("no", "NVIDIA GPU but no CUDA toolkit (/usr/local/cuda): ODM will compute the depth maps on the processor ",
           "(about 4 x slower per date). To use the GPU, install the CUDA toolkit first (see Known issues), then ",
           "canobs_install_odm(reinstall = TRUE).")
   }
   cmd <- paste0("cd ", shQuote(dir), " && ", shim, "bash configure.sh ", if (reinstall) "reinstall" else "install")
   sudo_free <- identical(suppressWarnings(system2("sudo", c("-n", "true"), stdout = FALSE, stderr = FALSE)), 0L)
   terminal <- isatty(stdin()) && !nzchar(Sys.getenv("RSTUDIO"))
   if (!sudo_free && !terminal) {
      # RStudio: its Terminal tab can ask the password; the compilation runs there, R stays free
      in_rstudio <- nzchar(Sys.getenv("RSTUDIO")) && requireNamespace("rstudioapi", quietly = TRUE) &&
         isTRUE(tryCatch(rstudioapi::isAvailable(), error = function(e) FALSE))
      if (in_rstudio) {
         id <- tryCatch(rstudioapi::terminalExecute(paste0(cmd, " 2>&1 | tee -a ", shQuote(log),
                                                           "; echo; echo '=== finished: run canobsR::canobs_install_odm() again in R'"),
                                                    show = TRUE), error = function(e) NULL)
         if (!is.null(id)) {
            .say("info", "the compilation of ODM runs in the Terminal tab of RStudio (next to the Console): type your ",
                 "administrator password there when it is asked (nothing is shown while typing). It takes 1 to 2 ",
                 "hours; R stays free meanwhile. When the Terminal shows '=== finished', run ",
                 "canobsR::canobs_install_odm() again: it checks and records ODM.")
            return(NULL)
         }
      }
      .say("info", "ODM installs system libraries with sudo (administrator password), which cannot be asked from ",
           "here. In a terminal (in RStudio: Tools > Terminal > New Terminal), run (1 to 2 hours):\n       ", cmd,
           "\n     then, in R: canobsR::canobs_install_odm()   (records ODM)")
      return(NULL)
   }
   .say("info", "compilation of ODM ", version, " in ", dir, ": 1 to 2 hours; sudo asks for your password. ",
        "Log: ", log)
   st <- system(paste0("bash -c ", shQuote(paste0("set -o pipefail; ", cmd, " 2>&1 | tee -a ", shQuote(log)))))
   if (!built())
      stop("The compilation of ODM failed (exit status ", st, "): see the end of ", log,
           ". To try again: canobs_install_odm(reinstall = TRUE).", call. = FALSE)
   .say("ok", "ODM ", .odm_version(run), " compiled in ", dir)
   run
}

#' Diagnosis of the installation of canobsR
#'
#' Prints what [canobs_setup()] installed and checks that it still works, without installing anything. Copy its
#' output (and the log file it names) in any bug report.
#' @return Invisibly, the configuration (see [canobs_config()]).
#' @export
canobs_sitrep <- function() {
   message("canobsR ", .canobs_build(), " | ", R.version.string, " | ",
           utils::sessionInfo()$running, " | ", Sys.info()[["machine"]])
   .check_reinstalled()
   for (v in c("PYTHONHOME", "PYTHONPATH")) if (nzchar(Sys.getenv(v)))
      .say("info", v, " is set (", Sys.getenv(v), "): canobsR and ODM ignore it, but other programs may not.")
   cfg <- canobs_config()
   if (is.null(cfg)) {
      .say("ko", "canobs_setup() has not been run on this computer (or its configuration was deleted).")
      return(invisible(NULL))
   }
   .say("info", "installed on ", cfg$date, " with canobsR ", cfg$canobsR, "; log: ", cfg$log)
   .say(if (file.exists(cfg$conda)) "ok" else "ko", "conda: ", cfg$conda)
   ok_py <- !is.null(cfg$python) && file.exists(cfg$python)
   if (ok_py && isTRUE(file.size(cfg$python) == 0)) {
      ok_py <- FALSE
      .say("ko", "Python environment '", cfg$envname, "': ", cfg$python, " is an EMPTY file (damaged environment): ",
           "canobsR::canobs_setup(reinstall = TRUE) rebuilds it")
   } else .say(if (ok_py) "ok" else "ko", "Python environment '", cfg$envname, "': ", cfg$python)
   if (ok_py) {
      r <- tryCatch(.canobs_python(c("-m", "canobspy", "info"), echo = FALSE), error = function(e) NULL)
      v <- tryCatch(jsonlite::fromJSON(utils::tail(strsplit(r$stdout, "\n")[[1]], 1)), error = function(e) NULL)
      if (is.null(v)) .say("ko", "canobspy cannot be imported: run canobs_setup()") else {
         .say("ok", "canobspy ", v$canobspy, ", Python ", v$python, ", GDAL ", v$gdal, ", AROSICS ", v$arosics,
              if (!is.null(v$metashape)) paste0(", Metashape ", v$metashape,
                                                if (isTRUE(v$metashape_activated)) " (licence activated)" else " (NO ACTIVATED LICENCE)"))
      }
      if (!is.null(v$canobspy_path)) {
         if (.same_dir(v$canobspy_path, .canobspy_dir())) .say("ok", "canobspy loaded from the package: ", v$canobspy_path)
         else .say("ko", "canobspy loaded from ", v$canobspy_path, ", NOT from the installed canobsR (",
                   .canobspy_dir(), "): another copy is found first (PYTHONPATH, or a canobspy installed in the ",
                   "environment). Remove it.")
      }
   }
   r <- tryCatch(.canobs_python(c("-c", paste0(
      "import json; from canobspy.resources import system_resources, auto_workers; r = system_resources(); ",
      "r['odm'] = auto_workers(1.5)[0]; r['arosics'] = auto_workers(2.7)[0]; print(json.dumps(r))")), echo = FALSE),
      error = function(e) NULL)
   res <- tryCatch(jsonlite::fromJSON(utils::tail(strsplit(r$stdout, "\n")[[1]], 1)), error = function(e) NULL)
   if (!is.null(res))
      .say("ok", "computer: ", res$cores, " processors, ", res$ram_total_gb, " GB of RAM; n_cores = \"auto\" gives ",
           res$odm, " ODM threads and ", res$arosics, " AROSICS processes (300 ha at 5 cm)")
   odm <- .find_odm(cfg$odm_path)
   .say(if (is.null(odm)) "no" else "ok", "ODM: ", if (is.null(odm)) "not found" else paste(.odm_version(odm), odm))
   if (is.null(odm)) .say("info", if (.is_windows()) "   canobsR::canobs_install_odm() installs it" else
                         "   with docker: generate_mosaics(..., odm_runner = \"docker\")")
   pw <- tryCatch(.canobs_python(c("-c", "from canobspy.resources import power_warning; print(power_warning())"),
                                 echo = FALSE)$stdout, error = function(e) "")
   if (nzchar(trimws(pw))) .say("ko", trimws(pw))
   pn <- tryCatch(.canobs_python(c("-c", "from canobspy.resources import power_plan_note; print(power_plan_note())"),
                                 echo = FALSE)$stdout, error = function(e) "")
   if (nzchar(trimws(pn))) .say("info", "note: ", trimws(pn))
   # free space: system disk (Windows, R temporary files, conda) and disk of the Python environment
   paths <- unique(c(if (.is_windows()) paste0(Sys.getenv("SystemDrive", "C:"), "/"), tempdir(), cfg$envdir))
   free <- tryCatch(.canobs_call("resources", "disk_free_gb", paths = I(paths), .echo = FALSE), error = function(e) NULL)
   for (p in names(free)) if (!is.null(free[[p]])) {
      low <- free[[p]] < 10
      .say(if (low) "ko" else "ok", "free space: ", free[[p]], " GB on the disk of ", p,
           if (low) " (low: free some space, and give generate_mosaics() a tmp_dir on another disk)")
   }
   smi <- Sys.which("nvidia-smi")
   gpu <- if (nzchar(smi)) tryCatch(suppressWarnings(system2(smi, c("--query-gpu=name,driver_version", "--format=csv,noheader"),
                                            stdout = TRUE, stderr = TRUE)), error = function(e) character(0))
   if (any(grepl("version mismatch", gpu, ignore.case = TRUE))) {
      # the NVIDIA driver was updated, but the old one is still loaded: the GPU is unusable until a restart
      .say("ko", "NVIDIA GPU unusable: 'Driver/library version mismatch' (the NVIDIA driver was updated): RESTART the ",
           "computer.")
   } else {
      gpu <- grep("failed|error", gpu, ignore.case = TRUE, value = TRUE, invert = TRUE)
      .say(if (length(gpu)) "ok" else "no", "NVIDIA GPU: ", if (length(gpu)) paste(gpu, collapse = "; ") else "none")
   }
   invisible(cfg)
}


#' Uninstall what canobsR installed outside R
#'
#' @description
#' Removes, after asking for each one, what [canobs_setup()] and its companions installed outside R:
#' * the Python environment of canobsR (`canobs`, with canobspy's dependencies and the Metashape module);
#' * Miniforge, only if it was installed by canobsR (in its own folder, see [canobs_setup()]);
#' * OpenDroneMap, only if it was installed by [canobs_install_odm()] (Windows: its own uninstaller);
#' * the configuration of canobsR (in the user folder; it also holds the logs of the installation).
#'
#' Nothing else is touched: a conda or an ODM that existed before is kept, as well as the mosaics and projects.
#' The R package itself is removed with `remove.packages("canobsR")`, after this function.
#'
#' @param ask logical. Asks before each removal (default in interactive sessions). With `FALSE`, everything listed
#'   above is removed.
#' @param odm logical. Also proposes to uninstall ODM (when installed by canobsR).
#'
#' @return Invisibly, a named logical vector: what was removed.
#' @export
#'
#' @examples
#' \dontrun{
#' canobsR::canobs_uninstall()
#' remove.packages("canobsR")
#' }
canobs_uninstall <- function(ask = interactive(), odm = TRUE) {
   cfg <- canobs_config()
   if (is.null(cfg)) {
      message("canobsR has no configuration on this computer: nothing to uninstall (remove.packages(\"canobsR\")).")
      return(invisible(c(environment = FALSE, miniforge = FALSE, odm = FALSE, configuration = FALSE)))
   }
   yes <- function(q) if (!ask) TRUE else isTRUE(utils::askYesNo(q, default = FALSE))
   done <- c(environment = FALSE, miniforge = FALSE, odm = FALSE, configuration = FALSE)
   own_conda <- !is.null(cfg$conda) && any(vapply(c(.default_conda_dir(), "C:/canobs-miniforge3"), function(d)
      startsWith(normalizePath(cfg$conda, winslash = "/", mustWork = FALSE), normalizePath(d, winslash = "/", mustWork = FALSE)),
      TRUE))
   conda_root <- if (own_conda) dirname(dirname(normalizePath(cfg$conda, winslash = "/", mustWork = FALSE))) else NULL
   message("canobsR installed on this computer:")
   if (!is.null(cfg$envdir)) message("  * Python environment: ", cfg$envdir)
   if (own_conda) message("  * Miniforge (installed by canobsR): ", conda_root)
   odm_dir <- if (!is.null(cfg$odm_path)) dirname(cfg$odm_path) else NULL
   odm_unins <- if (!is.null(odm_dir) && .is_windows()) list.files(odm_dir, "^unins[0-9]+\\.exe$", full.names = TRUE) else
      if (!is.null(odm_dir) && file.exists(file.path(odm_dir, ".canobsR_installed"))) odm_dir else character(0)
   if (odm && length(odm_unins)) message("  * OpenDroneMap: ", odm_dir)
   message("  * configuration and logs: ", .canobs_config_dir())

   # 1. environment (inside Miniforge if it is removed too: then removed with it)
   if (!is.null(cfg$envdir) && dir.exists(cfg$envdir) &&
       yes(paste0("Remove the Python environment of canobsR (", cfg$envdir, ")?"))) {
      ok <- tryCatch({ .run(cfg$conda, c("env", "remove", "-y", "-p", cfg$envdir), echo = "conda"); TRUE },
                     error = function(e) FALSE)
      if (!ok || dir.exists(cfg$envdir)) unlink(cfg$envdir, recursive = TRUE)
      done[["environment"]] <- !dir.exists(cfg$envdir)
      .say(if (done[["environment"]]) "ok" else "ko", "Python environment ", if (done[["environment"]]) "removed" else
         paste0("not removed: delete ", cfg$envdir, " by hand"))
   }
   # 2. Miniforge installed by canobsR
   if (own_conda && dir.exists(conda_root) && yes(paste0("Remove Miniforge, installed by canobsR (", conda_root, ")?"))) {
      unins <- file.path(conda_root, "Uninstall-Miniforge3.exe")
      if (.is_windows() && file.exists(unins)) try(system2(unins, "/S", wait = TRUE), silent = TRUE)
      if (dir.exists(conda_root)) unlink(conda_root, recursive = TRUE)
      done[["miniforge"]] <- !dir.exists(conda_root)
      .say(if (done[["miniforge"]]) "ok" else "ko", "Miniforge ", if (done[["miniforge"]]) "removed" else
         paste0("not removed: delete ", conda_root, " by hand"))
   }
   # 3. ODM (Windows installer of canobs_install_odm(): its uninstaller)
   if (odm && length(odm_unins) && yes(paste0("Uninstall OpenDroneMap (", odm_dir, ")?"))) {
      if (.is_windows()) try(system2(odm_unins[1], c("/VERYSILENT", "/SUPPRESSMSGBOXES", "/NORESTART"), wait = TRUE),
                             silent = TRUE)
      else unlink(odm_dir, recursive = TRUE)        # Linux: the folder compiled by canobs_install_odm()
      done[["odm"]] <- !file.exists(cfg$odm_path)
      .say(if (done[["odm"]]) "ok" else "ko", "OpenDroneMap ", if (done[["odm"]]) "uninstalled" else
         paste0("not uninstalled: Windows Settings > Apps, or ", odm_unins[1]))
   }
   # 4. configuration
   if (yes(paste0("Remove the configuration of canobsR (", .canobs_config_dir(), ")?"))) {
      unlink(.canobs_config_dir(), recursive = TRUE)
      done[["configuration"]] <- !dir.exists(.canobs_config_dir())
      .say("ok", "configuration removed")
   }
   message("Last step, if wanted: remove.packages(\"canobsR\") (in a new R session).")
   invisible(done)
}
