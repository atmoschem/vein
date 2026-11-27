options(encoding = "UTF-8")
library(vein) # vein
library(sf) # spatial data
library(cptcity) # 7120 colour palettes
library(ggplot2) # plots
library(eixport) # create wrfchemi
library(data.table) # faster data.frames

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
