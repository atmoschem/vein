#' Create a grid from a CMAQ I/O API file
#'
#' Construct the horizontal cell polygons of a CMAQ gridded I/O API NetCDF
#' file, for example an MCIP meteorology or emissions file. Geographic
#' (GDTYP 1) and Lambert conformal (GDTYP 2, with XCENT equal to P_GAM)
#' grids are supported.
#'
#' @param file Path to a gridded I/O API NetCDF file.
#' @param earth_radius Radius of the spherical Earth in metres used to create
#' the CMAQ domain. I/O API files do not generally record the Earth model;
#' use the value configured for the model (for example 6370000 for the
#' WRF sphere), not necessarily the example value.
#' @return An sf polygon grid in the file's coordinate system, ordered with
#' columns varying fastest, from the southernmost row northward. `id`, `col`
#' and `row` are one-based I/O API cell indices.
#' @details Use the grid as `g` in [emis_grid()] to allocate emissions.
#' This function does not create an I/O API emissions file. Emission units,
#' chemical speciation, temporal resolution and file export must be handled
#' separately for the intended CMAQ configuration.
#' @export
#' @examples
#' \dontrun{
#' g <- cmaq_grid("METCRO2D.nc", earth_radius = 6370000)
#' emissions_on_grid <- emis_grid(net, g, flux = FALSE)
#' }
cmaq_grid <- function(file, earth_radius) {
  if (!requireNamespace("ncdf4", quietly = TRUE)) {
    stop("Package 'ncdf4' is required to read CMAQ files")
  }
  if (length(earth_radius) != 1L || !is.numeric(earth_radius) ||
      is.na(earth_radius) || !is.finite(earth_radius) || earth_radius <= 0) {
    stop("'earth_radius' must be a positive finite number in metres")
  }
  nc <- ncdf4::nc_open(file)
  on.exit(ncdf4::nc_close(nc))

  get_att <- function(name) {
    x <- ncdf4::ncatt_get(nc, 0, name)
    if (!x$hasatt || !is.numeric(x$value) || length(x$value) != 1L ||
        !is.finite(x$value)) {
      stop("Missing or invalid I/O API global attribute: ", name)
    }
    x$value
  }
  ftype <- ncdf4::ncatt_get(nc, 0, "FTYPE")
  if (ftype$hasatt && (!is.numeric(ftype$value) || length(ftype$value) != 1L ||
                       is.na(ftype$value) || ftype$value != 1)) {
    stop("CMAQ file must be a gridded I/O API file (FTYPE = 1)")
  }
  gdtyp <- get_att("GDTYP")
  if (!gdtyp %in% c(1, 2)) {
    stop("Unsupported I/O API GDTYP: ", gdtyp, "; supported types are 1 and 2")
  }
  ncol <- get_att("NCOLS")
  nrow <- get_att("NROWS")
  xorig <- get_att("XORIG")
  yorig <- get_att("YORIG")
  xcell <- get_att("XCELL")
  ycell <- get_att("YCELL")
  if (ncol < 1 || nrow < 1 || ncol != floor(ncol) || nrow != floor(nrow) ||
      xcell <= 0 || ycell <= 0) {
    stop("I/O API grid dimensions and cell sizes must be positive")
  }
  sphere <- paste0(" +R=", format(earth_radius, scientific = FALSE, trim = TRUE))
  if (gdtyp == 1) {
    crs <- paste0("+proj=longlat", sphere, " +no_defs")
  } else {
    pgam <- get_att("P_GAM")
    if (get_att("XCENT") != pgam) {
      stop("Lambert grids with XCENT different from P_GAM are not supported")
    }
    crs <- paste0("+proj=lcc +lat_1=", get_att("P_ALP"),
                  " +lat_2=", get_att("P_BET"),
                  " +lon_0=", pgam,
                  " +lat_0=", get_att("YCENT"), sphere, " +units=m +no_defs")
  }
  geom <- sf::st_make_grid(
    sf::st_sfc(crs = crs), cellsize = c(xcell, ycell),
    offset = c(xorig, yorig), n = c(ncol, nrow)
  )
  sf::st_sf(id = seq_along(geom),
            col = rep(seq_len(ncol), times = nrow),
            row = rep(seq_len(nrow), each = ncol),
            geometry = geom)
}
