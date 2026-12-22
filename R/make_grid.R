#' Creates rectangular grid for emission allocation
#'
#' @description \code{make_grid} creates a sf grid of polygons. When `spobj` is
#' a spatial object, the spatial reference is taken from that object. When
#' `spobj` is a character path to a CMAQ I/O API `GRIDDESC` file, the grid is
#' built directly from the grid description using the internal `cmaq_grid()`
#' helper.
#'
#' @param spobj A spatial object of class sp, sf, or bbox, or a character path
#' to a CMAQ I/O API `GRIDDESC` file.
#' @param width Width of grid cell. It is recommended to use projected values.
#' Ignored when `spobj` is a `GRIDDESC` file path.
#' @param height Height of grid cell. Ignored when `spobj` is a `GRIDDESC`
#' file path.
#' @param crs coordinate reference system in numeric format from
#' http://spatialreference.org/ to transform/project spatial data using sf::st_transform.
#' When missing (default), the grid keeps the crs of `spobj` (or the native
#' I/O API projection CRS for a `GRIDDESC` file). When it is supplied, the
#' grid is transformed to `crs`, e.g. 3857, Pseudo Mercator.
#' @param grid_name Character name of the grid to read when `spobj` is a
#' `GRIDDESC` file containing more than one grid. If `NULL` (default) and the
#' file defines a single grid, that grid is selected automatically.
#' @param earth_radius Numeric spherical Earth radius in metres used for a
#' `GRIDDESC` projection. I/O API `GRIDDESC` files do not record the Earth
#' model; the default `6370000` matches the WRF/MCIP sphere.
#' @return A grid of polygons class 'sf'. For `GRIDDESC` inputs, columns `id`,
#' `col`, and `row` hold one-based I/O API indices ordered with columns varying
#' fastest from the southernmost row northward.
#' @importFrom sf st_as_sf st_sf st_crs st_bbox st_sfc st_as_sfc st_make_grid
#' @export
#' @examples \dontrun{
#' data(net)
#' grid <- make_grid(net, width = 0.5/102.47) #500 mts
#' plot(grid, axes = TRUE) #class sf
#' # From a CMAQ I/O API GRIDDESC file
#' g_cmaq <- make_grid("GRIDDESC", grid_name = "SE_3km")
#' }
make_grid <- function(spobj,
                      width,
                      height = width,
                      crs = 3857,
                      grid_name = NULL,
                      earth_radius = 6370000) {

  if (length(crs) == 1L && is.character(crs) && substr(crs, 1, 5) == "+init") {
    warning("GDAL Message 1: +init=epsg:XXXX syntax is deprecated.
         It might return a CRS with a non-EPSG compliant axis order.")
  }
  if (!inherits(spobj, "character")) {

    if (inherits(spobj, "bbox")) {
      spobj <- sf::st_as_sfc(spobj)
      spobj <- sf::st_sf(geometry = spobj)

    }

    net <- sf::st_as_sf(spobj)
    # from sf::st_make_grid
    # g <- sf::st_make_grid(x = net, cellsize = width, ...)
    makinggrid <- function(x,
                           cellsize = c(width, height),
                           offset = sf::st_bbox(x)[1:2],
                           # n = c(10, 10),
                           crs =  sf::st_crs(x),
                           what = "polygons") {
      bb = sf::st_bbox(x)
      nx = ceiling((bb[3] - offset[1]) / cellsize[1])
      ny = ceiling((bb[4] - offset[2]) / cellsize[2])
      cat(paste0("Number of lon points: ", nx, "\n",
        "Number of lat points: ", ny, "\n\n"))
      xc = offset[1] + (0:nx) * cellsize[1]
      yc = offset[2] + (0:ny) * cellsize[2]

      if (what == "polygons") {
        ret = vector("list", nx * ny)
        square = function(x1, y1, x2, y2) {
          sf::st_polygon(list(matrix(c(x1, x2, x2, x1, x1, y1, y1, y2, y2, y1), 5)))
        }
        for (i in 1:nx) for (j in 1:ny)
          ret[[(j - 1) * nx + i]] = square(xc[i], yc[j], xc[i + 1], yc[j + 1])
      }
      sf::st_sfc(ret, crs = sf::st_crs(x))
    }
    g <- makinggrid(x = net, cellsize = c(width, height))
    gg <- sf::st_sf(id = 1:length(g), geometry = g)
    if (!missing(crs)) {
      gg <- sf::st_transform(gg, crs)
    }
    return(gg)
  } else {
    gg <- cmaq_grid(
      file = spobj,
      grid_name = grid_name,
      earth_radius = earth_radius
    )
    if (!missing(crs)) {
      gg <- sf::st_transform(gg, crs)
    }
    return(gg)
  }
}

parse_griddesc <- function(file) {
  if (!is.character(file) || length(file) != 1L || is.na(file)) {
    stop("'file' must be a single path to a GRIDDESC file")
  }
  if (!file.exists(file)) {
    stop("GRIDDESC file not found: ", file)
  }
  raw <- readLines(file, warn = FALSE)
  # Strip inline '!' comments outside quotes and drop blank lines
  strip_comment <- function(line) {
    in_q <- FALSE
    q_ch <- ""
    chars <- strsplit(line, "", fixed = TRUE)[[1]]
    for (i in seq_along(chars)) {
      ch <- chars[i]
      if (in_q) {
        if (ch == q_ch) in_q <- FALSE
      } else if (ch == "'" || ch == "\"") {
        in_q <- TRUE
        q_ch <- ch
      } else if (ch == "!") {
        return(trimws(substr(line, 1L, i - 1L)))
      }
    }
    trimws(line)
  }
  lines <- vapply(raw, strip_comment, character(1), USE.NAMES = FALSE)
  lines <- lines[nzchar(lines)]

  is_sep <- function(line) {
    grepl("^['\"]\\s*['\"]$", line)
  }
  unquote <- function(line) {
    m <- regexpr("^(['\"])(.*?)\\1", line, perl = TRUE)
    if (m < 1L) return(NULL)
    txt <- regmatches(line, m)
    name <- trimws(substr(txt, 2L, nchar(txt) - 1L))
    rest <- trimws(substr(line, attr(m, "match.length") + 1L, nchar(line)))
    list(name = name, rest = rest)
  }

  seps <- which(vapply(lines, is_sep, logical(1)))
  if (length(seps) >= 2L && seps[1] == 1L) {
    coord_lines <- if (seps[2] > seps[1] + 1L) {
      lines[(seps[1] + 1L):(seps[2] - 1L)]
    } else character(0)
    grid_end <- if (length(seps) >= 3L) seps[3] - 1L else length(lines)
    grid_lines <- if (grid_end >= seps[2] + 1L) {
      lines[(seps[2] + 1L):grid_end]
    } else character(0)
  } else if (length(seps) >= 1L) {
    coord_lines <- if (seps[1] > 1L) lines[1L:(seps[1] - 1L)] else character(0)
    grid_end <- if (length(seps) >= 2L) seps[2] - 1L else length(lines)
    grid_lines <- if (grid_end >= seps[1] + 1L) {
      lines[(seps[1] + 1L):grid_end]
    } else character(0)
  } else {
    stop("Invalid GRIDDESC format: missing section separator lines (' ')")
  }

  if (length(coord_lines) < 2L || length(coord_lines) %% 2L != 0L) {
    stop("Invalid GRIDDESC coordinate section in: ", file)
  }
  coords <- list()
  for (i in seq(1L, length(coord_lines), by = 2L)) {
    nm <- unquote(coord_lines[i])
    if (is.null(nm) || !nzchar(nm$name)) {
      stop("Invalid coordinate name in GRIDDESC: ", coord_lines[i])
    }
    vals <- suppressWarnings(as.numeric(strsplit(coord_lines[i + 1L], "[[:space:],]+")[[1]]))
    if (length(vals) != 6L || any(!is.finite(vals))) {
      stop("Invalid coordinate parameters for '", nm$name, "': ", coord_lines[i + 1L])
    }
    coords[[nm$name]] <- list(
      gdtyp = vals[1],
      p_alp = vals[2],
      p_bet = vals[3],
      p_gam = vals[4],
      xcent = vals[5],
      ycent = vals[6]
    )
  }

  if (length(grid_lines) < 2L || length(grid_lines) %% 2L != 0L) {
    stop("Invalid GRIDDESC grid section in: ", file)
  }
  grids <- list()
  for (i in seq(1L, length(grid_lines), by = 2L)) {
    gn <- unquote(grid_lines[i])
    if (is.null(gn) || !nzchar(gn$name)) {
      stop("Invalid grid name in GRIDDESC: ", grid_lines[i])
    }
    cn <- unquote(grid_lines[i + 1L])
    if (is.null(cn) || !nzchar(cn$name)) {
      stop("Invalid grid definition for '", gn$name, "': ", grid_lines[i + 1L])
    }
    vals <- suppressWarnings(as.numeric(strsplit(cn$rest, "[[:space:],]+")[[1]]))
    if (length(vals) != 7L || any(!is.finite(vals))) {
      stop("Invalid grid parameters for '", gn$name, "': ", grid_lines[i + 1L])
    }
    grids[[gn$name]] <- list(
      coord_name = cn$name,
      xorig = vals[1],
      yorig = vals[2],
      xcell = vals[3],
      ycell = vals[4],
      ncol = vals[5],
      nrow = vals[6],
      nthik = vals[7]
    )
  }
  list(coords = coords, grids = grids)
}

cmaq_grid <- function(file, grid_name = NULL, earth_radius = 6370000) {
  if (length(earth_radius) != 1L || !is.numeric(earth_radius) ||
      is.na(earth_radius) || !is.finite(earth_radius) || earth_radius <= 0) {
    stop("'earth_radius' must be a positive finite number in metres")
  }
  gd <- parse_griddesc(file)
  avail <- names(gd$grids)
  if (is.null(grid_name)) {
    if (length(avail) != 1L) {
      stop(
        "GRIDDESC contains multiple grids (", paste(avail, collapse = ", "),
        "); please specify 'grid_name'"
      )
    }
    grid_name <- avail[1]
  } else if (!is.character(grid_name) || length(grid_name) != 1L ||
             !(grid_name %in% avail)) {
    stop(
      "Grid '", grid_name, "' not found in GRIDDESC. Available grids: ",
      paste(avail, collapse = ", ")
    )
  }

  gdef <- gd$grids[[grid_name]]
  cdef <- gd$coords[[gdef$coord_name]]
  if (is.null(cdef)) {
    stop(
      "Coordinate system '", gdef$coord_name, "' referenced by grid '",
      grid_name, "' is not defined in GRIDDESC"
    )
  }
  if (gdef$ncol < 1 || gdef$nrow < 1 ||
      gdef$ncol != floor(gdef$ncol) || gdef$nrow != floor(gdef$nrow) ||
      gdef$xcell <= 0 || gdef$ycell <= 0) {
    stop("I/O API grid dimensions and cell sizes must be positive")
  }

  sphere <- paste0(" +R=", format(earth_radius, scientific = FALSE, trim = TRUE))
  if (cdef$gdtyp == 1) {
    crs <- paste0("+proj=longlat", sphere, " +no_defs")
  } else if (cdef$gdtyp == 2) {
    if (abs(cdef$xcent - cdef$p_gam) > 1e-4) {
      stop("Lambert grids with XCENT different from P_GAM are not supported")
    }
    crs <- paste0(
      "+proj=lcc +lat_1=", cdef$p_alp,
      " +lat_2=", cdef$p_bet,
      " +lon_0=", cdef$p_gam,
      " +lat_0=", cdef$ycent,
      sphere, " +units=m +no_defs"
    )
  } else {
    stop(
      "Unsupported I/O API GDTYP: ", cdef$gdtyp,
      "; supported types are 1 (lat-lon) and 2 (Lambert conformal)"
    )
  }

  geom <- sf::st_make_grid(
    sf::st_sfc(crs = crs),
    cellsize = c(gdef$xcell, gdef$ycell),
    offset = c(gdef$xorig, gdef$yorig),
    n = c(gdef$ncol, gdef$nrow)
  )
  sf::st_sf(
    id = seq_along(geom),
    col = rep(seq_len(gdef$ncol), times = gdef$nrow),
    row = rep(seq_len(gdef$nrow), each = gdef$ncol),
    geometry = geom
  )
}
