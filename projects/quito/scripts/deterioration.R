# Helpers for hot_exhaust_eea.R and cold_start_eea.R ####
#
# Mileage deterioration (emis_det) follows the EEA degradation for gasoline
# passenger cars and light commercial vehicles. It applies to CO, HC and NOx
# and to the species computed from them (NMHC, NO, NO2), never to CO2, PM or
# fuel consumption.
#
# emis_det() returns one factor per age, so it has to multiply each age column
# of `veh` (links x ages). `veh * efdet` would recycle the factors down the
# links instead. apply_det() works on a copy, so `veh` stays unchanged from one
# pollutant to the next.
#
# CO2 is computed from fuel consumption by carbon balance (EEA):
#   CO2 = 44.011 * FC / (12.011 + 1.008 * rH:C + 16 * rO:C), with rO:C = 0.

det_pols <- c("CO", "HC", "NMHC", "NOx", "NO", "NO2")
det_veh <- c("PC", "LCV") # metadata$v_eea_old
det_fuel <- c("G") # metadata$fuel_eea_old

det_factor <- function(pol, cc, cate, km, apply = TRUE) {
  if (!apply || !pol %in% det_pols) {
    return(1)
  }
  po <- if (pol %in% c("NOx", "NO", "NO2")) {
    "NOx"
  } else if (pol %in% c("HC", "NMHC")) {
    "HC"
  } else {
    "CO"
  }
  if (!cc %in% c("<=1400", "1400_2000", ">2000")) cc <- "<=1400"
  km <- units::set_units(km, "km") # vein >= 2.0 requires units
  as.numeric(emis_det(po = po, cc = cc, eu = cate, km = km))
}

apply_det <- function(veh, efdet) {
  if (length(efdet) == 1 && all(efdet == 1)) {
    return(veh)
  }
  stopifnot(length(efdet) == ncol(veh))
  for (k in seq_len(ncol(veh))) {
    veh[[k]] <- veh[[k]] * efdet[k]
  }
  veh
}

co2_per_fc <- function(fuel) {
  rhc <- ifelse(fuel == "D", 1.86, ifelse(fuel %in% c("LPG", "GLP"), 2.525, 1.80))
  44.011 / (12.011 + 1.008 * rhc)
}
