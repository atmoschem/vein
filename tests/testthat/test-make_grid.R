context("emis_grid")

data(net)
g <- make_grid(net, 1 / 102.47 / 2)
names(net)
netsf <- sf::st_as_sf(net)
netg <- emis_grid(spobj = netsf[, c("ldv", "hdv")], g = g, sr = 31983)

test_that("emis_grid works", {
  expect_equal(make_grid(spobj = net, width = 1 / 102.47 / 2)$id[1], 1)
})

test_that("emis_grid works", {
  expect_equal(make_grid(net, 1 / 102.47 / 2, crs = 31983)$id[1], 1)
})

b <- sf::st_bbox(net)
test_that("emis_grid works", {
  expect_equal(make_grid(b, 1 / 102.47 / 2, crs = 31983)$id[1], 1)
})

test_that("make_grid reads a Lambert GRIDDESC file and matches I/O API layout", {
  gd <- tempfile(fileext = ".txt")
  on.exit(unlink(gd), add = TRUE)
  writeLines(c(
    "' '",
    "'LAM_20S46W'",
    "  2  -26.848  -13.848  -46.340  -46.340  -20.2511463",
    "' '",
    "'TEST_3km'",
    "'LAM_20S46W'  -591000.0  -600000.0  3000.0  3000.0  4  3  1",
    "' '"
  ), gd)

  gc <- make_grid(gd)
  expect_s3_class(gc, "sf")
  expect_equal(nrow(gc), 12L)
  expect_equal(gc$id, 1:12)
  expect_equal(gc$col, rep(1:4, times = 3))
  expect_equal(gc$row, rep(1:3, each = 4))
  expect_equal(sf::st_bbox(gc)[["xmin"]], -591000)
  expect_equal(sf::st_bbox(gc)[["ymin"]], -600000)
  expect_equal(sf::st_bbox(gc)[["xmax"]], -591000 + 4 * 3000)
  expect_equal(sf::st_bbox(gc)[["ymax"]], -600000 + 3 * 3000)
  expect_true(grepl("\\+proj=lcc", sf::st_crs(gc)$proj4string))
  expect_true(grepl("\\+R=6370000", sf::st_crs(gc)$proj4string))

  gc_wgs <- make_grid(gd, crs = 4326)
  expect_equal(sf::st_crs(gc_wgs), sf::st_crs(4326))
})

test_that("make_grid handles lat-lon, multi-grid selection, and comments", {
  gd <- tempfile(fileext = ".txt")
  on.exit(unlink(gd), add = TRUE)
  writeLines(c(
    "! sample GRIDDESC",
    "' '",
    "'LATLON'",
    "  1  0.0  0.0  0.0  0.0  0.0",
    "' '",
    "'GRID_A'",
    "'LATLON'  -47.0  -24.0  0.1  0.1  2  2  1 ! inline comment",
    "'GRID_B'",
    "'LATLON'  -48.0  -25.0  0.2  0.2  3  2  1",
    "' '"
  ), gd)

  expect_error(make_grid(gd), "multiple grids")
  expect_error(make_grid(gd, grid_name = "NOPE"), "not found")

  gb <- make_grid(gd, grid_name = "GRID_B")
  expect_equal(nrow(gb), 6L)
  expect_true(grepl("\\+proj=longlat", sf::st_crs(gb)$proj4string))
  expect_equal(sf::st_bbox(gb)[["xmin"]], -48.0)
  expect_equal(sf::st_bbox(gb)[["ymax"]], -25.0 + 0.4)
})

test_that("make_grid validates GRIDDESC errors and works with emis_grid", {
  expect_error(make_grid("/no/such/GRIDDESC"), "not found")

  gd_bad <- tempfile(fileext = ".txt")
  on.exit(unlink(gd_bad), add = TRUE)
  writeLines(c(
    "' '",
    "'LAM_BAD'",
    "  2  -26.848  -13.848  -46.340  -45.000  -20.2511463",
    "' '",
    "'G1'",
    "'LAM_BAD'  0.0  0.0  1000.0  1000.0  2  2  1",
    "' '"
  ), gd_bad)
  expect_error(make_grid(gd_bad), "XCENT")
  expect_error(make_grid(gd_bad, earth_radius = 0), "earth_radius")

  gd_unsup <- tempfile(fileext = ".txt")
  on.exit(unlink(gd_unsup), add = TRUE)
  writeLines(c(
    "' '",
    "'POL'",
    "  6  1.0  45.0  -98.0  -98.0  40.0",
    "' '",
    "'G1'",
    "'POL'  0.0  0.0  1000.0  1000.0  2  2  1",
    "' '"
  ), gd_unsup)
  expect_error(make_grid(gd_unsup), "Unsupported.*GDTYP")

  gd_sp <- tempfile(fileext = ".txt")
  on.exit(unlink(gd_sp), add = TRUE)
  bb <- sf::st_bbox(sf::st_transform(net, 4326))
  writeLines(c(
    "' '",
    "'LL'",
    "  1  0.0  0.0  0.0  0.0  0.0",
    "' '",
    "'SP_TEST'",
    sprintf("'LL'  %.6f  %.6f  0.01  0.01  20  20  1", bb[["xmin"]], bb[["ymin"]]),
    "' '"
  ), gd_sp)
  g_sp <- make_grid(gd_sp)
  eg <- emis_grid(spobj = netsf[, c("ldv", "hdv")], g = g_sp, sr = 31983)
  expect_s3_class(eg, "sf")
  expect_equal(nrow(eg), nrow(g_sp))
})
