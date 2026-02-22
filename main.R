# =============================================================================
# =================================================================
# MICROPLASTICS AND PARASITES IN TWO SARDINELLA SPECIES
# =================================================================
# Author: Pedro Morais
# Date: 2026-02-18
# main.R — Run this file to execute the full analysis pipeline.
#
# All paths are relative to the project root (where this file lives).
# Open this project via the .Rproj file to ensure the working directory
# is set correctly before running.
#
# Scripts are independent and can be run individually or all at once.
# =============================================================================
#
# Script 1 — Descriptive statistics (tables)
#   Reads:   data/raw/MP_Parasites_SM_SA_2026.xlsx
#   Writes:  output/Script_1/  (.xlsx, .csv, .txt tables)
#
# Script 2 — 6-panel bar chart figure
#   Reads:   data/raw/MP_Parasites_SM_SA_2026.xlsx
#   Writes:  output/Script_2/  (.tiff)
#
# Script 3 — 8-panel box plot figure
#   Reads:   data/raw/MP_Parasites_SM_SA_2026.xlsx
#   Writes:  output/Script_3/  (.tiff)
#
# Script 4 — Full statistical analysis (regression, ZI models, reports)
#   Reads:   data/raw/MP_Parasites_SM_SA_2026.xlsx
#   Writes:  output/Script_4/  (.tiff figures + .txt reports)
#
# Script 5 — Statistical methodology document
#   Writes:  output/Script_5/  (.txt)
# =============================================================================

source("R/1_Sardinella_Microplastics_Descriptive_Stats.R")
source("R/2_Sardinella_Microplastics_Images_Descriptive_Stats.R")
source("R/3_Sardinella_Microplastics_Boxplots.R")
source("R/4_Sardinella_Microplastics_Data_Analyses.R")
source("R/5_Sardinella_Microplastics_Stat_Methods.R")
