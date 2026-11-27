options(encoding = "UTF-8")
library(vein) # vein
library(sf) # spatial data
library(cptcity) # 7120 colour palettes
library(ggplot2) # plots
library(eixport) # create wrfchemi
library(data.table) # faster data.frames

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
