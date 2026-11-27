options(encoding = "UTF-8")
library(vein) # vein
library(sf) # spatial data
library(cptcity) # 7120 colour palettes
library(ggplot2) # plots
library(eixport) # create wrfchemi
library(data.table) # faster data.frames
sessionInfo()

# 0 Configuration
print("0 configuracion")
language <- "spanish" # spanish portuguese english
path <- "config/inventory_ecuador_2026.xlsx"

if (file.exists(path)) {
  readxl::excel_sheets(path)
  metadata <- readxl::read_xlsx(path = path, sheet = "metadata")
  mileage <- readxl::read_xlsx(path = path, sheet = "mileage")
  tfs <- readxl::read_xlsx(path = path, sheet = "tfs")
  veh <- readxl::read_xlsx(path = path, sheet = "fleet_age")
  fuel <- readxl::read_xlsx(path = path, sheet = "fuel")
  (UFS <- unique(fuel$UF))
  fuel_spec <- readxl::read_xlsx(path = path, sheet = "fuel_spec")
  met <- readxl::read_xlsx(path = path, sheet = "met")
  euro <- readxl::read_xlsx(path = path, sheet = "euro")
  tech <- readxl::read_xlsx(path = path, sheet = "tech")
  im_ok <- readxl::read_xlsx(path = path, sheet = "im_ok")
  im_co <- readxl::read_xlsx(path = path, sheet = "im_co")
  im_hc <- readxl::read_xlsx(path = path, sheet = "im_hc")
  im_nox <- readxl::read_xlsx(path = path, sheet = "im_nox")
  im_pm <- readxl::read_xlsx(path = path, sheet = "im_pm25")
} else {
  # xlsx not available: rebuild the configuration from the prepared rds
  message("xlsx not found: using prepared config/*.rds as input")
  metadata <- readRDS("config/metadata.rds")
  mileage <- readRDS("config/mileage.rds")
  # the prepared rds already carries units ("km"): strip them so add_lkm()
  # below applies once (otherwise they become km^2 and emis_det() fails)
  mileage[] <- lapply(mileage, function(z) if (inherits(z, "units")) as.numeric(z) else z)
  tfs <- readRDS("config/tfs.rds")
  veh <- readRDS("config/fleet_age.rds")
  fuel <- readRDS("config/fuel.rds")
  (UFS <- unique(fuel$UF))
  fuel_spec <- readRDS("config/fuel_spec.rds")
  met <- readRDS("config/met.rds")
  euro <- readRDS("config/euro.rds")
  tech <- readRDS("config/tech.rds")
  im_ok <- readRDS("config/im_ok.rds")
  im_co <- readRDS("config/im_co.rds")
  im_hc <- readRDS("config/im_hc.rds")
  im_nox <- readRDS("config/im_nox.rds")
  im_pm <- readRDS("config/im_pm.rds")
}
year <- as.integer(Sys.getenv("QUITO_YEAR", "2024")) # inventory year: 2024 or 2025
month <- 6
agemax <- 40
provincia <- "QU"
col_region <- "UF" # esta columna debe estar presente en fuel y met
scale <- "none"
theme <- "black" # dark clean ing
delete_directories <- FALSE

# 2025 fleet: the 2025 model-year registrations were incomplete when the data
# was collected, so the 2024 cohort is used for the 2025 model year (as in the
# 2024-2025 inventory). config.R then keeps the `agemax` newest model years.
if (year == 2025) {
  vc <- setdiff(names(veh), "Year")
  veh[veh$Year == year, vc] <- veh[veh$Year == (year - 1), vc]
}

source("config/config.R", encoding = "UTF-8")
rm(list = ls())
gc()
