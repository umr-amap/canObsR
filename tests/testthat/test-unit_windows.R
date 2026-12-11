test_that("the layout gives one path per crown, fields of the mosaic left for canobspy", {
   df <- data.frame(id = c(2603, 12), species = c("Klainedoxa gabonensis", NA), family = c("Irvingiaceae", "Fabaceae"))
   expect_equal(canobsR:::.uw_paths(df, "{species}/ID_{id}_{species}_{epoch}"),
                c("Klainedoxa gabonensis/ID_2603_Klainedoxa gabonensis_{epoch}", "indet/ID_12_indet_{epoch}"))
   expect_equal(canobsR:::.uw_paths(df, "ID_{id}_{species}/ID_{id}_{species}_{epoch}.jpeg")[1],
                "ID_2603_Klainedoxa gabonensis/ID_2603_Klainedoxa gabonensis_{epoch}")
   expect_equal(canobsR:::.uw_paths(df, "{family}/{year}/ID_{id}_{date}")[2], "Fabaceae/{year}/ID_12_{date}")
   expect_equal(canobsR:::.uw_paths(data.frame(n = 1, sp = "a/b: c."), "{sp}/{n}_{epoch}", tree_col = "n"), "a-b- c/1_{epoch}")
})

test_that("bad layouts are refused", {
   df <- data.frame(id = 1:2, species = "x")
   expect_error(canobsR:::.uw_paths(df, "{species}/ID_{id}"), "epoch")
   expect_error(canobsR:::.uw_paths(df, "{species}_{epoch}"), "same images")
   expect_error(canobsR:::.uw_paths(df, "{genus}/{id}_{epoch}"), "Unknown in the layout: \\{genus\\}")
   expect_error(canobsR:::.uw_paths(df, "../{id}_{epoch}"), "inside out_dir")
   expect_error(canobsR:::.uw_paths(df, "{id_{epoch}"), "Unmatched|Unknown")
})

test_that("dates are read strictly", {
   expect_equal(canobsR:::.uw_date("2025-01-15", "from"), "20250115")
   expect_equal(canobsR:::.uw_date("20250115", "from"), "20250115")
   expect_equal(canobsR:::.uw_date(as.Date("2025-01-15"), "from"), "20250115")
   expect_null(canobsR:::.uw_date(NULL, "from"))
   expect_error(canobsR:::.uw_date("15/01/2025", "from"), "not understood")
})

test_that("crowns are selected by ids and species, non-polygons left out", {
   g <- sf::st_sfc(sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 0)))),
                   sf::st_polygon(list(rbind(c(2, 2), c(3, 2), c(3, 3), c(2, 2)))), sf::st_point(c(5, 5)), crs = 32633)
   cr <- sf::st_sf(id = 1:3, species = c("a", "b", "a"), geometry = g)
   expect_equal(canobsR:::.uw_select(cr, NULL, "a", "id", "species")$id, c(1, 3))
   expect_warning(s <- canobsR:::.uw_select(cr, c(2, 9), NULL, "id", "species"), "9")
   expect_equal(s$id, 2)
   expect_error(canobsR:::.uw_select(cr, NULL, NULL, "tree", "species"), "tree_col")
   expect_warning(p <- canobsR:::.uw_polygons(cr, "id"), "left out")
   expect_equal(p$id, 1:2)
})

test_that("unit windows are made, then skipped (only where canobs_setup() was run)", {
   skip_if(is.null(canobsR::canobs_config()), "canobs_setup() not run")
   d <- file.path(tempdir(), "uw"); unlink(d, recursive = TRUE); dir.create(file.path(d, "mos"), recursive = TRUE)
   r <- terra::rast(nrows = 400, ncols = 400, nlyrs = 3, xmin = 500000, xmax = 500020, ymin = 9500000, ymax = 9500020,
                    crs = "EPSG:32633", vals = 100)
   terra::writeRaster(r, file.path(d, "mos", "site_20250101.tif"), datatype = "INT1U")
   terra::writeRaster(r, file.path(d, "mos", "site_20250115_M4E.tif"), datatype = "INT1U")
   cr <- sf::st_sf(id = 1:2, species = c("Sp a", NA), geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(500005, 9500005), c(500008, 9500005), c(500008, 9500008), c(500005, 9500005)))),
      sf::st_polygon(list(rbind(c(600005, 9500005), c(600008, 9500005), c(600008, 9500008), c(600005, 9500005)))),
      crs = 32633))
   uw <- suppressMessages(extract_unit_windows(file.path(d, "mos"), cr, file.path(d, "out"), buffer = 2, size = 64, n_cores = 1))
   expect_equal(nrow(uw), 4)
   expect_equal(uw$status, c("done", "no data", "done", "no data"))
   expect_true(all(file.exists(uw$file)))
   expect_true(file.exists(file.path(d, "out", "Sp a", "ID_1_Sp a_20250115_M4E.jpeg")))
   uw2 <- suppressMessages(extract_unit_windows(file.path(d, "mos"), cr, file.path(d, "out"), buffer = 2, size = 64))
   expect_true(all(uw2$status == "exists"))
})
