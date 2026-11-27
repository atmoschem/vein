###########################################################
###                                                    ####
###   ANNUAL EMISSIONS INVENTORY FOR QUITO, ECUADOR    ####
###                                                    ####
###########################################################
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

# 1) Network ####
print("Network")
# SUMO network of the DMQ (149 218 links). It is not in the repository: see
# LEEME.md. network/synthetic_quito.gpkg has the same columns for a quick test.
net_file <- "network/net_sumo_v2.gpkg"
if (!file.exists(net_file)) stop(net_file, " not found: see LEEME.md")
net <- st_read(net_file)
#net <- net[1:100, ]
crs <- 31986
categories <- c(
  "pc",
  "lcv",
  "trucks",
  "bus",
  "mc",
  "taxi",
  "capacity",
  "ps",
  "ffs"
)
source("scripts/net.R", encoding = "UTF-8")
rm(list = ls())
gc()

# 2) Traffic ####
print("traffic")
language <- "spanish" # english spanish portuguese
net <- readRDS("network/net.rds")
metadata <- readRDS("config/metadata.rds")
categories <- c("pc", "lcv", "trucks", "bus", "mc") # in network/net.gpkg
veh <- readRDS("config/fleet_age.rds")
verbose <- FALSE
year <- as.integer(Sys.getenv("QUITO_YEAR", "2024")) # inventory year: 2024 or 2025
theme <- "black" # dark clean ink
k_D <- 1
k_G <- 1

ispeed <- TRUE
tfs <- readRDS("config/tfs.rds")
ps <- "ps"
ffs <- "ffs"
capacity <- "capacity"
source("scripts/traffic.R", encoding = "UTF-8")
rm(list = ls())
gc()

# 3) Estimation ####
print("Estimación de consumo de combustible")
language <- "spanish" # english spanish portuguese
tfs <- readRDS("config/tfs.rds")
metadata <- readRDS("config/metadata.rds")
mileage <- readRDS("config/mileage.rds")
veh <- readRDS("config/fleet_age.rds")
net <- readRDS("network/net.rds")
met <- readRDS("config/met.rds")
euro <- readRDS("config/euro.rds")
tech <- readRDS("config/tech.rds")
speed <- readRDS("network/speed.rds")
verbose <- FALSE
year <- as.integer(Sys.getenv("QUITO_YEAR", "2024")) # inventory year: 2024 or 2025
remove_fuel <- c("ELEC", "HY")

# fuel calibration with fuel consumption data
fuel <- readRDS("config/fuel.rds")
pol <- "FC"
provincia <- "QU"
factor_emi <- 365 / (nrow(tfs) / 24) # hourly to annual
source("scripts/fuel_eval_eea.R", encoding = "UTF-8", echo = F)
rm(list = ls())
gc()

# Exhaust ####
print("Tubo de escape caliente")
language <- "spanish" # english spanish portuguese
metadata <- readRDS("config/metadata.rds")
tfs <- readRDS("config/tfs.rds")
mileage <- readRDS("config/mileage.rds")
veh <- readRDS("config/fleet_age.rds")
net <- readRDS("network/net.rds")
met <- readRDS("config/met.rds")
speed <- readRDS("network/speed.rds")
euro <- readRDS("config/euro.rds")
tech <- readRDS("config/tech.rds")
fuel_spec <- readRDS("config/fuel_spec.rds")
verbose <- FALSE
year <- as.integer(Sys.getenv("QUITO_YEAR", "2024")) # inventory year: 2024 or 2025
nt <- min(32, check_nt()) # OpenMP threads (does not change the results)
remove_fuel <- c("ELEC", "HY", "GLP")

IM <- FALSE
im_ok <- readRDS("config/im_ok.rds")
im_co <- readRDS("config/im_co.rds")
im_hc <- readRDS("config/im_hc.rds")
im_nox <- readRDS("config/im_nox.rds")
im_pm <- readRDS("config/im_pm.rds")

pol <- c(
  "CO",
  "HC",
  "NMHC",
  "NOx",
  "CO2",
  "PM",
  "NO2",
  "NO"
)
source("scripts/hot_exhaust_eea.R", encoding = "UTF-8")

pol <- c(
  "CO",
  "NOx",
  "NMHC",
  "HC",
  "NO",
  "NO2",
  "CO2"
)
source("scripts/cold_start_eea.R", encoding = "UTF-8")
rm(list = ls())
gc()

# Evaporatives ####
print("Evaporativas")
language <- "spanish" # english spanish portuguese
# provincia <- "PI"
metadata <- readRDS("config/metadata.rds")
mileage <- readRDS("config/mileage.rds")
veh <- readRDS("config/fleet_age.rds")
net <- readRDS("network/net.rds")
met <- readRDS("config/met.rds")
euro <- readRDS("config/euro.rds")
tfs <- readRDS("config/tfs.rds")
tech <- readRDS("config/tech.rds")
fuel_spec <- readRDS("config/fuel_spec.rds")
verbose <- FALSE
year <- as.integer(Sys.getenv("QUITO_YEAR", "2024")) # inventory year: 2024 or 2025
source("scripts/evaporatives_eea.R", encoding = "UTF-8")
rm(list = ls())
gc()

# paved roads ####
language <- "spanish" # english spanish
metadata <- readRDS("config/metadata.rds")
mileage <- readRDS("config/mileage.rds")
tfs <- readRDS("config/tfs.rds")
net <- readRDS("network/net.rds")
veh <- readRDS("config/fleet_age.rds")
lkm <- net$lkm
tf_PC <- tfs$PC_MINI_G # hourly profiles (columns of config/tfs.rds)
tf_LCV <- tfs$LCV_NI_G
tf_TRUCKS <- tfs$TRUCKS_RT_7_D
tf_BUS <- tfs$BUS_UB_15_18_D
tf_MC <- tfs$MC_2S_50_G
sL1 <- 2.4 # silt [g/m^2] se ADT < 500 (CENMA CHILE) i
sL2 <- 0.7 # silt [g/m^2] se 500 < ADT < 5000 (CENMA CHILE)
sL3 <- 0.6 # silt [g/m^2] se 5000 < ADT < 10000 (CENMA CHILE)
sL4 <- 0.3 # silt [g/m^2] se ADT > 10000 (CENMA CHILE)
source("scripts/paved_roads.R", encoding = "UTF-8")
rm(list = ls())
gc()

# Wear ####
print("desgaste de frenos y neumaticos")
language <- "spanish" # english spanish portuguese
# provincia <- "PI"
# provincia <- unique(fuel$region)[as.numeric(basename(getwd()))]
metadata <- readRDS("config/metadata.rds")
mileage <- readRDS("config/mileage.rds")
veh <- readRDS("config/fleet_age.rds")
net <- readRDS("network/net.rds")
speed <- readRDS("network/speed.rds")
met <- readRDS("config/met.rds")
euro <- readRDS("config/euro.rds")
tech <- readRDS("config/tech.rds")
fuel_spec <- readRDS("config/fuel_spec.rds")
tfs <- readRDS("config/tfs.rds")
verbose <- FALSE
year <- as.integer(Sys.getenv("QUITO_YEAR", "2024")) # inventory year: 2024 or 2025
nt <- min(32, check_nt()) # OpenMP threads (does not change the results)
source("scripts/wear_eea.R", encoding = "UTF-8")
rm(list = ls())
gc()

# Post-estimation ####
# GHG species are listed in `ghg_pols` in scripts/post.R (currently CO2).
print("pos-estimacion")
language <- "spanish" # english spanish portuguese
net <- readRDS("network/net.rds")
tfs <- readRDS("config/tfs.rds")
# g <- make_grid(net, width = 1000)
# WRF domain 4 (141 x 141 cells): not in the repository, see LEEME.md
if (!file.exists("wrf/wrfinput_d04")) stop("wrf/wrfinput_d04 not found: see LEEME.md")
g <- eixport::wrf_grid("wrf/wrfinput_d04")
factor_emi <- 365 / (nrow(tfs) / 24) # hourly to annual
# Number of lat points 141
# Number of lon points 141
crs <- 31986
years <- as.integer(Sys.getenv("QUITO_YEAR", "2024")) # inventory year: 2024 or 2025
source("scripts/post.R", encoding = "UTF-8")
rm(list = ls())
gc()

# NetCDF ####
print("netcdf")
language <- "spanish" # english spanish portuguese
year <- as.integer(Sys.getenv("QUITO_YEAR", "2024")) # inventory year: 2024 or 2025
source("scripts/nc.R", encoding = "UTF-8")
rm(list = ls())
gc()

# plots ####
print("plots")
language <- "spanish" # english portuguese
metadata <- readRDS("config/metadata.rds")
tfs <- readRDS("config/tfs.rds")
veh <- readRDS("config/fleet_age.rds")

pol <- c("CO", "NMHC_EXHAUST_G", "NO", "NO2", "PM2.5")
year <- as.integer(Sys.getenv("QUITO_YEAR", "2024")) # inventory year: 2024 or 2025
factor_emi <- 365 / (nrow(tfs) / 24) # hourly to annual
hours <- 8
bg <- "white"
pal <- "mpl_viridis" # procura mais paletas com ?cptcity::find_cpt
breaks <- "quantile" # "sd" "quantile" "pretty"
tit <- "Emisiones en Quito, Ecuador"
source("scripts/plots.R")

# plots2 ####
source("scripts/plots2.R", encoding = "UTF-8")
rm(list = ls())
gc()

# MECH ####
print("Mecanismos quimicos")
# "CB4", "CB05","CB05opt2", "S99", "S7","CS7", "S7T", "S11", "S11D","S16C","S18B","RADM2", "RACM2","MOZT1" "CBMZ"
mechs <- c("CBMZ", "CB05", "S99", "RADM2")
for (z in seq_along(mechs)) {
  print(mechs[z])
  language <- "spanish" # portuguese english spanish
  net <- readRDS("network/net.rds")
  g <- eixport::wrf_grid("wrf/wrfinput_d04")
  pol <- c("CO", "NO", "NO2")
  # g/mol: CO = 28; vein NO is NO2-equivalent mass (NO = NOx*(1-fNO2), with
  # NOx expressed as NO2), so NO also uses 46; NO2 = 46
  mol <- c(12 + 16, 14 + 16 * 2, 14 + 16 * 2)
  aer <- "pmneu2" # pmiag, pmneu
  mech <- mechs[z]
  source("scripts/mech2.R", encoding = "UTF-8")
}

#for this part need a lot of memory
# WRF CHEM ####
mechs <- c("CBMZ", "S99", "RADM2", "CB05")
mechs <- "CBMZ"
for (z in seq_along(mechs)) {
  print(mechs[z])
  mech <- mechs[z]
  language <- "english" # english spanish
  tfs <- readRDS("config/tfs.rds")
  net <- readRDS("network/net.rds")
  cols <- 141
  rows <- 141
  wrf_times <- 24 # ?
  dir_wrfinput <- "wrf"
  dir_wrfchemi <- "wrf"
  domain <- 4
  hours <- 0
  io_style_emissions <- 1 # 2 for all the hours, 1 for two emission files 0-12z
  n_aero <- 11 # PM species (10 from pmneu2 + E_PM_10; re-checked in scripts/wrf.R)
  rotate <- "cols" # see ?GriddedEmissionsArray
  source("scripts/wrf.R", encoding = "UTF-8")
}
