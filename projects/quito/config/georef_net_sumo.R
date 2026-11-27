# Georeferences the SUMO network of Quito for VEIN.
#
# The SUMO export has, for each link, the flows of the base hour by group (pc,
# lcv, trucks, bus, mc, taxi), the peak speed (ps), the free-flow speed (ffs)
# and the capacity, with the geometry in SUMO local coordinates. SUMO writes the
# transformation in the header of the .net.xml:
#   <location netOffset="-701839.49,82599.75"
#             convBoundary="0.00,0.00,133800.82,124491.44"
#             origBoundary="-79.397347,-0.775365,-77.859056,0.500065"
#             projParameter="+proj=utm +zone=17 +ellps=WGS84 +datum=WGS84 +units=m +no_defs"/>
# UTM coordinate = local coordinate - netOffset. This script applies it and
# transforms to EPSG:31986 (SIRGAS 1995 / UTM 17N), the CRS of the project. It
# only changes the geometry: the links, their order and attributes stay the same.
#
# This is how network/net_sumo_v2.gpkg of the 2024-2025 inventory was made
# (16 Oct 2026, from quito_dmq_sin_filtrar_guayasamin_fix.net.xml). The script
# needs the SUMO export in local coordinates, which is not in the repository.
# Run from the project folder:
#   Rscript config/georef_net_sumo.R

suppressMessages(library(sf))

file_local <- "network/net_sumo_v2_local.gpkg" # SUMO export, local coordinates
file_out <- "network/net_sumo_v2.gpkg" # read by scripts/02_main_network.R
file_netxml <- "network/quito_dmq_sin_filtrar_guayasamin_fix.net.xml" # optional

# transformation of the 2024-2025 network; read from the .net.xml when present
netOffset <- c(-701839.49, 82599.75)
projParameter <- "+proj=utm +zone=17 +ellps=WGS84 +datum=WGS84 +units=m +no_defs"
if (file.exists(file_netxml)) {
  head_xml <- paste(readLines(file_netxml, n = 200, warn = FALSE), collapse = " ")
  loc <- regmatches(head_xml, regexpr("<location[^>]*>", head_xml))
  netOffset <- as.numeric(strsplit(sub('.*netOffset="([^"]*)".*', "\\1", loc), ",")[[1]])
  projParameter <- sub('.*projParameter="([^"]*)".*', "\\1", loc)
}
cat("netOffset:", netOffset, "\nprojParameter:", projParameter, "\n")

v2 <- st_read(file_local, quiet = TRUE)
gg <- st_geometry(v2)
gg2 <- st_sfc(lapply(gg, function(g) {
  m <- unclass(g)
  m[, 1] <- m[, 1] - netOffset[1]
  m[, 2] <- m[, 2] - netOffset[2]
  st_linestring(m)
}))
net <- st_set_geometry(v2, gg2)
st_crs(net) <- projParameter
net <- st_transform(net, 31986)

cat("links:", nrow(net), "| columns:", paste(names(net), collapse = ", "), "\n")
cat(
  "bbox lon/lat:", paste(round(st_bbox(st_transform(net, 4326)), 4), collapse = " "),
  "(inside the SUMO origBoundary -79.3973 -0.7754 -77.8591 0.5001)\n"
)
st_write(net, file_out, delete_dsn = TRUE, layer_options = "GEOMETRY_NAME=geom", quiet = TRUE)
cat("saved", file_out, "\n")
