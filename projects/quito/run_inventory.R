###########################################################
###                                                    ####
###   ANNUAL EMISSIONS INVENTORY FOR QUITO, ECUADOR    ####
###                                                    ####
###########################################################
# Steps 01 to 11, as run for the 2024-2025 inventory (see LEEME.md).
# The year comes from the QUITO_YEAR environment variable (default 2024):
#   QUITO_YEAR=2025 Rscript run_inventory.R > run_2025.log 2>&1
# or, in R: Sys.setenv(QUITO_YEAR = "2025"); source("run_inventory.R")
# Steps 12 (chemical mechanism) and 13 (wrfchemi) are in main_split.R.
message("\n== inventory year: ", Sys.getenv("QUITO_YEAR", "2024"), " ==")
message("\n== 01_main_config.R | configuration ==")
source("scripts/01_main_config.R", encoding = "UTF-8")
message("\n== 02_main_network.R | network ==")
source("scripts/02_main_network.R", encoding = "UTF-8")
message("\n== 03_main_traffic.R | traffic ==")
source("scripts/03_main_traffic.R", encoding = "UTF-8")
message("\n== 04_main_fuel.R | fuel consumption ==")
source("scripts/04_main_fuel.R", encoding = "UTF-8")
message("\n== 05_main_exhaust.R | hot exhaust + cold start ==")
source("scripts/05_main_exhaust.R", encoding = "UTF-8")
message("\n== 06_main_evaporatives.R | evaporatives ==")
source("scripts/06_main_evaporatives.R", encoding = "UTF-8")
message("\n== 07_main_paved_roads.R | paved roads ==")
source("scripts/07_main_paved_roads.R", encoding = "UTF-8")
message("\n== 08_main_wear.R | wear ==")
source("scripts/08_main_wear.R", encoding = "UTF-8")
message("\n== 09_main_post.R | post-estimation ==")
source("scripts/09_main_post.R", encoding = "UTF-8")
message("\n== 10_main_nc.R | NetCDF ==")
source("scripts/10_main_nc.R", encoding = "UTF-8")
message("\n== 11_main_plots.R | plots ==")
source("scripts/11_main_plots.R", encoding = "UTF-8")

cat("\n============================================\n")
cat("INVENTORY DONE at", format(Sys.time()), "\n")
cat("============================================\n")
