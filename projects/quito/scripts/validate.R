# Checks a finished run against the published 2024-2025 inventory.
# From the project folder, after run_inventory.R:
#   QUITO_YEAR=2024 Rscript scripts/validate.R
# or, in R: Sys.setenv(QUITO_YEAR = "2024"); source("scripts/validate.R")

suppressPackageStartupMessages({
  library(data.table)
  library(ncdf4)
})
options(width = 120)
year <- as.integer(Sys.getenv("QUITO_YEAR", "2024"))
hdr <- function(x) cat("\n== ", x, " ==\n", sep = "")

# Published totals, t/year (typical day x 365), and calibration factors.
# PM10 includes the exhaust PM (all exhaust PM is < 2.5 um).
ref <- list(
  "2024" = c(
    CO2 = 2939723.97, CO = 31759.84, NOx = 8893.87, NO = 7889.83, NO2 = 1004.04,
    HC = 1487.67, NMHC = 1503.83, PM2.5 = 3355.13, PM10 = 12429.93,
    k_D = 2.9630, k_G = 4.4891
  ),
  "2025" = c(
    CO2 = 2829292.86, CO = 29657.39, NOx = 8719.43, NO = 7715.49, NO2 = 1003.94,
    HC = 1400.21, NMHC = 1415.95, PM2.5 = 3315.13, PM10 = 12270.89,
    k_D = 2.9935, k_G = 4.1882
  )
)[[as.character(year)]]

d <- fread(
  "post/DF/emissions.csv.gz",
  select = c("g", "veh", "fuel", "type_emi", "pollutant", "age")
)

# totals: PM2.5 is pollutant "PM" (exhaust, wear and road dust) ####
tot <- d[, .(t = sum(g) * 365 / 1e6), by = pollutant]
tot[pollutant == "PM", pollutant := "PM2.5"]
pm_exhaust <- d[pollutant == "PM" & type_emi == "Exhaust", sum(g)] * 365 / 1e6
tot[pollutant == "PM10", t := t + pm_exhaust]
k <- readRDS("config/k_last.rds")
run <- c(setNames(tot$t, tot$pollutant), k_D = k[["D"]], k_G = k[["G"]])

hdr(paste("Annual totals (t/yr) and calibration factors,", year))
if (is.null(ref)) {
  print(round(run, 4))
} else {
  cmp <- data.table(
    variable = names(ref),
    published = ref,
    run = round(run[names(ref)], 4)
  )
  cmp[, diff_pct := round(100 * (run / published - 1), 3)]
  print(cmp)
  cat("Published totals are rounded to 0.01 t and k to 4 decimals.\n")
}

# fuel closure ####
hdr("Fuel: estimated vs sold (t/yr)")
fuel <- as.data.table(readRDS("config/fuel.rds"))
fuel[, sold_t := as.numeric(consumption_lt) / 1000 * as.numeric(density_tm3)]
fc <- fread("emi/FC.csv")
fc_fuel <- fc[, .(estimated_t = sum(g) * 365 / 1e6), by = fuel]
fcc <- merge(fuel[, .(fuel, sold_t)], fc_fuel, by = "fuel")
fcc[, ratio := round(estimated_t / sold_t, 6)]
print(fcc)
cat("LPG is not calibrated, so only D and G should have ratio 1.\n")

# CO2 and carbon balance ####
hdr("CO2 vs carbon in the fuel sold")
co2_g <- 44.011 / (12.011 + 1.008 * 1.80)
co2_d <- 44.011 / (12.011 + 1.008 * 1.86)
co2_run <- d[pollutant == "CO2", sum(g)] * 365 / 1e6
co2_fuel <- fuel[fuel == "G", sold_t] * co2_g + fuel[fuel == "D", sold_t] * co2_d
cat(sprintf(
  "CO2 inventory: %.0f t | from fuel sold: %.0f t | ratio %.6f\n",
  co2_run, co2_fuel, co2_run / co2_fuel
))
r <- merge(
  fc[, .(FC = sum(g)), by = .(veh, fuel, type_emi)],
  d[pollutant == "CO2", .(CO2 = sum(g)), by = .(veh, type_emi)],
  by = c("veh", "type_emi")
)[, ratio := CO2 / FC]
cat(sprintf(
  "CO2/FC gasoline: %.4f to %.4f (expected %.4f) | diesel: %.4f to %.4f (expected %.4f)\n",
  min(r[fuel == "G", ratio]), max(r[fuel == "G", ratio]), co2_g,
  min(r[fuel == "D", ratio]), max(r[fuel == "D", ratio]), co2_d
))

# species ####
hdr("Species consistency (exhaust and cold start)")
ex <- d[type_emi %in% c("Exhaust", "Cold"), .(g = sum(g)), by = pollutant]
s <- setNames(ex$g, ex$pollutant)
cat(sprintf(
  "(NO + NO2) / NOx = %.6f | NMHC / HC = %.3f\n",
  (s[["NO"]] + s[["NO2"]]) / s[["NOx"]], s[["NMHC"]] / s[["HC"]]
))
cat("rows with negative emissions:", d[g < 0, .N], "\n")

# NetCDF ####
hdr("NetCDF")
f_nc <- sprintf("post/nc/emissions_%d.nc", year)
if (file.exists(f_nc)) {
  nc <- nc_open(f_nc)
  cat("variables:", paste(sort(names(nc$var)), collapse = ", "), "\n")
  for (v in intersect(c("CO2", "PM10"), names(nc$var))) {
    x <- ncvar_get(nc, v)
    cat(sprintf(
      "%s: dims %s | negative cells %d | NaN %d\n",
      v, paste(dim(x), collapse = " x "), sum(x < 0, na.rm = TRUE), sum(is.na(x))
    ))
  }
  nc_close(nc)
} else {
  cat(f_nc, "not found\n")
}
