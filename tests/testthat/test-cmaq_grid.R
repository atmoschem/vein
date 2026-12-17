context("CMAQ grid")

make_cmaq_file <- function(attributes) {
  file <- tempfile(fileext = ".nc")
  dim <- ncdf4::ncdim_def("COL", "", seq_len(2))
  var <- ncdf4::ncvar_def("dummy", "", list(dim))
  nc <- ncdf4::nc_create(file, var)
  for (name in names(attributes)) ncdf4::ncatt_put(nc, 0, name, attributes[[name]])
  ncdf4::nc_close(nc)
  file
}

test_that("CMAQ grid follows I/O API cell coordinates and ordering", {
  skip_if_not_installed("ncdf4")
  attrs <- list(FTYPE = 1L, GDTYP = 2L, NCOLS = 3L, NROWS = 2L,
                XORIG = -3000, YORIG = -2000, XCELL = 1000, YCELL = 2000,
                P_ALP = 30, P_BET = 60, P_GAM = -97, XCENT = -97, YCENT = 40)
  file <- make_cmaq_file(attrs)
  on.exit(unlink(file))
  g <- cmaq_grid(file, 6370000)
  expect_equal(g$id, 1:6)
  expect_equal(g$col, c(1L, 2L, 3L, 1L, 2L, 3L))
  expect_equal(g$row, c(1L, 1L, 1L, 2L, 2L, 2L))
  expect_equal(as.numeric(sf::st_bbox(g)), c(-3000, -2000, 0, 2000))
  expect_equal(as.numeric(sf::st_bbox(g[4, ])), c(-3000, 0, -2000, 2000))
  center <- sf::st_transform(sf::st_sfc(sf::st_point(c(0, 0)), crs = sf::st_crs(g)), 4326)
  expect_equal(unname(sf::st_coordinates(center)[1, ]), c(-97, 40), tolerance = 1e-5)
  expect_match(sf::st_crs(g)$wkt, "6370000")

  points <- sf::st_sf(emission = c(3, 5),
                      geometry = sf::st_sfc(sf::st_point(c(-2500, -1000)),
                                            sf::st_point(c(-500, 1000)),
                                            crs = sf::st_crs(g)))
  allocated <- suppressMessages(emis_grid(points, g, type = "points", flux = FALSE))
  expect_equal(allocated$emission, c(3, 0, 0, 0, 0, 5))
  attrs$XCENT <- -96
  bad <- make_cmaq_file(attrs)
  on.exit(unlink(bad), add = TRUE)
  expect_error(cmaq_grid(bad, 6370000), "XCENT")
})

test_that("CMAQ grid supports geographic domains and rejects invalid metadata", {
  skip_if_not_installed("ncdf4")
  attrs <- list(GDTYP = 1L, NCOLS = 2L, NROWS = 1L,
                XORIG = -80, YORIG = 30, XCELL = 0.5, YCELL = 1)
  file <- make_cmaq_file(attrs)
  on.exit(unlink(file))
  g <- cmaq_grid(file, 6370000)
  expect_true(sf::st_is_longlat(g))
  expect_equal(as.numeric(sf::st_bbox(g)), c(-80, 30, -79, 31))
  expect_error(cmaq_grid(file, 0), "earth_radius")

  attrs$GDTYP <- 6L
  bad <- make_cmaq_file(attrs)
  on.exit(unlink(bad), add = TRUE)
  expect_error(cmaq_grid(bad, 6370000), "Unsupported.*GDTYP")
  attrs$GDTYP <- 1L
  attrs$XCELL <- 0
  bad_size <- make_cmaq_file(attrs)
  on.exit(unlink(bad_size), add = TRUE)
  expect_error(cmaq_grid(bad_size, 6370000), "positive")
  attrs$XCELL <- NULL
  missing <- make_cmaq_file(attrs)
  on.exit(unlink(missing), add = TRUE)
  expect_error(cmaq_grid(missing, 6370000), "XCELL")
  attrs$XCELL <- 1
  attrs$FTYPE <- 2L
  boundary <- make_cmaq_file(attrs)
  on.exit(unlink(boundary), add = TRUE)
  expect_error(cmaq_grid(boundary, 6370000), "FTYPE")
})
