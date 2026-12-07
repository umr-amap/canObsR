# build of canobsR loaded in this R session (to detect a reinstallation without restarting R)
.canobs_loaded <- new.env(parent = emptyenv())

.onLoad <- function(libname, pkgname) {
   .canobs_loaded$build <- .canobs_build(libname)
}

# "1.0.0, commit 5ef0c6e (PPierre22/canObsR@v1-restructure)", from the DESCRIPTION file installed on disk
.canobs_build <- function(lib = NULL) {
   d <- tryCatch(suppressWarnings(utils::packageDescription("canobsR", lib.loc = lib)), error = function(e) NULL)
   if (!is.list(d)) return(NA_character_)
   paste0(d$Version, if (!is.null(d$RemoteSha)) paste0(", commit ", substr(d$RemoteSha, 1, 7)),
          if (!is.null(d$RemoteUsername)) paste0(" (", d$RemoteUsername, "/", d$RemoteRepo,
                                                 if (!is.null(d$RemoteRef) && d$RemoteRef != "HEAD") paste0("@", d$RemoteRef), ")"),
          if (!is.null(d$Packaged)) paste0(", built ", sub(";.*", "", d$Packaged)))
}

# TRUE (with a message) if canobsR was reinstalled since this R session loaded it: the code in memory is the old one
.check_reinstalled <- function(warn = TRUE) {
   now <- .canobs_build()
   old <- .canobs_loaded$build
   if (is.null(old) || is.na(old) || is.na(now) || identical(old, now)) return(invisible(FALSE))
   if (warn) .say("ko", "canobsR was reinstalled since this R session loaded it (in memory: ", old, "; on disk: ", now,
                  "): RESTART R (RStudio: Session > Restart R), otherwise the old code runs.")
   invisible(TRUE)
}

# Reminders when canobsR is attached (library(canobsR)): only what blocks the use of the package. Reads the
# configuration saved by canobs_setup() (no Python call: instantaneous). suppressPackageStartupMessages() hides them.
.onAttach <- function(libname, pkgname) {
   cfg <- tryCatch(canobs_config(), error = function(e) NULL)
   msg <- character(0)
   if (is.null(cfg)) {
      msg <- "The Python environment of canobsR is not installed yet: run canobsR::canobs_setup() once."
   } else {
      if (is.null(cfg$odm_path) || !file.exists(cfg$odm_path))
         msg <- c(msg, paste0("ODM (default photogrammetry engine) not found: ",
                              if (.Platform$OS.type == "windows") "canobsR::canobs_install_odm()" else "use odm_runner = \"docker\""))
      if (!is.null(cfg$versions$metashape) && !isTRUE(cfg$versions$metashape_activated))
         msg <- c(msg, paste0("Metashape module installed but no activated licence (engine = \"metashape\" unusable): ",
                              "canobsR::canobs_activate_metashape(\"<licence key>\")"))
   }
   if (length(msg)) packageStartupMessage(paste0("canobsR: ", msg, collapse = "\n"),
                                          "\n(diagnosis: canobsR::canobs_sitrep())")
}

# Address of a page of the documentation site (first URL of the DESCRIPTION file): .doc_url("articles/Known-issues.html")
.doc_url <- function(page = "") {
   u <- tryCatch(strsplit(utils::packageDescription("canobsR")$URL, "[, \n]+")[[1]][1], error = function(e) NULL)
   if (is.null(u) || is.na(u)) u <- "https://ppierre22.github.io/canObsR/"
   paste0(sub("/?$", "/", u), page)
}

# Provenance written by canobspy in the journals and in the metadata of the GeoTIFF files it makes: version and
# commit of canobsR (the versions of AROSICS, GDAL and of the photogrammetry engine are added on the Python side)
.provenance <- function(...) {
   b <- sub(", built .*$", "", .canobs_build())
   c(list(canobsR = if (is.na(b)) as.character(utils::packageVersion("canobsR")) else b), list(...))
}
