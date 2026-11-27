# Fuel-quality correction table for vein >= 2.0 ####
# fuel_corr() returns one row per vehpol ("LDVG.CO", "HDV.PM", ...) and Euro
# class. The scripts also need HC, NMHC, NO and NO2, which are aliases of COV
# and NOx.

if (!exists("euros")) euros <- c("PRE", "I", "II", "III", "IV", "V", "VI", "VIc")
if (!exists("fc")) {
  fc <- as.list(fuel_spec$value)
  names(fc) <- paste0(fuel_spec$fuel, "_", fuel_spec$parameter)
}

fcorr <- as.data.table(fuel_corr(
  euro = euros,
  g = c(e100 = fc$G_e100, aro = fc$G_aro, o2 = fc$G_o2,
        e150 = fc$G_e150, olefin = fc$G_olefin, s = fc$G_s),
  d = c(den = fc$D_den, pah = fc$D_pah, cn = fc$D_cn,
        t95 = fc$D_t95, s = fc$D_s)
))

add_corr_alias <- function(dt, from, to) {
  x <- copy(dt[grepl(paste0("\\.", from, "$"), vehpol)])
  x[, vehpol := sub(paste0("\\.", from, "$"), paste0(".", to), vehpol)]
  x
}

fcorr <- rbind(
  fcorr,
  add_corr_alias(fcorr, "COV", "HC"),
  add_corr_alias(fcorr, "COV", "NMHC"),
  add_corr_alias(fcorr, "NOx", "NO"),
  add_corr_alias(fcorr, "NOx", "NO2")
)
