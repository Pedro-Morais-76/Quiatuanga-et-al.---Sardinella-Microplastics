# =================================================================
# MICROPLASTICS AND PARASITES DESCRIPTIVE STATISTICS
# =================================================================
# Author: Pedro-Morais
# Date: 2026-02-18
# 
# This script calculates comprehensive descriptive statistics for
# microplastic and parasite data in two Sardinella species.
#
# Statistical Tables Generated:
#   1. Sample size by species
#   2. Microplastic prevalence (% individuals with MPs)
#   3. Microplastic descriptive statistics (fibers, fragments, totals)
#   4. Parasite prevalence (% individuals with parasites)
#   5. Combined microplastic + parasite prevalence
#   6. Microplastic type distribution (% fibers vs fragments)
#   7. Microplastic color distribution (5 colors with counts and %)
#   8. Parasite type distribution (% nematodes vs trematodes)
#   9. Parasite descriptive statistics (nematodes, trematodes, totals)
#   10. Total parasite descriptive statistics
#   11. Fish morphometrics descriptive statistics (length and weight)
#
# Output: Multi-sheet Excel file + individual TXT files + CSV file in Descriptive_Stats subfolder
# =================================================================

# -----------------------------------------------------------------
# SECTION 1: SETUP AND LIBRARIES
# -----------------------------------------------------------------

library(readxl)
library(dplyr)
library(tidyr)
library(openxlsx)

# -----------------------------------------------------------------
# SECTION 2: DATA LOADING AND PREPARATION
# -----------------------------------------------------------------

cat("Loading data...\n")

# Read the data
data <- read_excel("data/raw/Sardinella_Microplastics_Data.xlsx")

# Rename columns for easier reference
colnames(data)[2] <- "Species"
colnames(data)[3] <- "Fibers"
colnames(data)[4] <- "Fragments"
colnames(data)[5] <- "Nematods"
colnames(data)[6] <- "Trematods"
colnames(data)[10] <- "Species_Color"
colnames(data)[11] <- "Black"
colnames(data)[12] <- "Blue"
colnames(data)[13] <- "Purple"
colnames(data)[14] <- "Red"
colnames(data)[15] <- "White"

# Replace species codes with full names
data$Species <- ifelse(data$Species == "SA", "S. aurita", "S. maderensis")
data$Species_Color <- ifelse(data$Species_Color == "SA", "S. aurita", "S. maderensis")

# Calculate totals
data <- data |>
  mutate(
    Total_MP = Fibers + Fragments,
    Total_Parasites = Nematods + Trematods
  )

# -----------------------------------------------------------------
# SECTION 3: CALCULATE DESCRIPTIVE STATISTICS
# -----------------------------------------------------------------

cat("Calculating descriptive statistics...\n")

# --- Table 1: Sample Size ---
cat("  1. Sample size by species...\n")
sample_size <- data |>
  group_by(Species) |>
  summarise(N = n(), .groups = "drop")

# --- Table 2: Microplastic Prevalence ---
cat("  2. Microplastic prevalence...\n")
prevalence <- data |>
  mutate(Has_MP = ifelse(Total_MP > 0, "With", "Without")) |>
  group_by(Species, Has_MP) |>
  summarise(Count = n(), .groups = "drop") |>
  group_by(Species) |>
  mutate(
    Total = sum(Count),
    Percentage = round((Count / Total) * 100, 1)
  ) |>
  ungroup()

prevalence_wide <- prevalence |>
  pivot_wider(names_from = Has_MP, values_from = c(Count, Percentage)) |>
  select(-Total)

# --- Table 3: Microplastic Descriptive Statistics ---
cat("  3. Microplastic descriptive statistics (fibers, fragments, totals)...\n")
mp_stats <- data |>
  group_by(Species) |>
  summarise(
    N = n(),
    Mean_Fibers = round(mean(Fibers, na.rm = TRUE), 1),
    SD_Fibers = round(sd(Fibers, na.rm = TRUE), 1),
    SE_Fibers = round(sd(Fibers, na.rm = TRUE) / sqrt(sum(!is.na(Fibers))), 1),
    Median_Fibers = median(Fibers, na.rm = TRUE),
    Min_Fibers = min(Fibers, na.rm = TRUE),
    Max_Fibers = max(Fibers, na.rm = TRUE),
    Mean_Fragments = round(mean(Fragments, na.rm = TRUE), 1),
    SD_Fragments = round(sd(Fragments, na.rm = TRUE), 1),
    SE_Fragments = round(sd(Fragments, na.rm = TRUE) / sqrt(sum(!is.na(Fragments))), 1),
    Median_Fragments = median(Fragments, na.rm = TRUE),
    Min_Fragments = min(Fragments, na.rm = TRUE),
    Max_Fragments = max(Fragments, na.rm = TRUE),
    Mean_Total_MP = round(mean(Total_MP, na.rm = TRUE), 1),
    SD_Total_MP = round(sd(Total_MP, na.rm = TRUE), 1),
    SE_Total_MP = round(sd(Total_MP, na.rm = TRUE) / sqrt(sum(!is.na(Total_MP))), 1),
    Median_Total_MP = median(Total_MP, na.rm = TRUE),
    Min_Total_MP = min(Total_MP, na.rm = TRUE),
    Max_Total_MP = max(Total_MP, na.rm = TRUE),
    .groups = "drop"
  )

# --- Table 4: Parasite Prevalence ---
cat("  4. Parasite prevalence...\n")
parasite_prevalence <- data |>
  mutate(Has_Parasites = ifelse(Total_Parasites > 0, "With", "Without")) |>
  group_by(Species, Has_Parasites) |>
  summarise(Count = n(), .groups = "drop") |>
  group_by(Species) |>
  mutate(
    Total = sum(Count),
    Percentage = round((Count / Total) * 100, 1)
  ) |>
  ungroup()

parasite_prevalence_wide <- parasite_prevalence |>
  pivot_wider(names_from = Has_Parasites, values_from = c(Count, Percentage)) |>
  select(-Total)

# --- Table 5: Combined Microplastic + Parasite Prevalence ---
cat("  5. Combined microplastic + parasite prevalence...\n")
combined_prevalence <- data |>
  mutate(
    Has_MP = (Fibers + Fragments) > 0,
    Has_Parasites = (Nematods + Trematods) > 0,
    Category = case_when(
      Has_MP & Has_Parasites ~ "With both",
      !Has_MP & !Has_Parasites ~ "Without both",
      TRUE ~ "With one"
    )
  ) |>
  group_by(Species, Category) |>
  summarise(Count = n(), .groups = "drop") |>
  group_by(Species) |>
  mutate(
    Total = sum(Count),
    Percentage = round((Count / Total) * 100, 1)
  ) |>
  ungroup()

combined_prevalence_wide <- combined_prevalence |>
  pivot_wider(names_from = Category, values_from = c(Count, Percentage)) |>
  select(-Total)

# --- Table 6: Microplastic Type Distribution ---
cat("  6. Microplastic type distribution (% fibers vs fragments)...\n")
mp_type_percentage <- data |>
  group_by(Species) |>
  summarise(
    Total_Fibers = sum(Fibers, na.rm = TRUE),
    Total_Fragments = sum(Fragments, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    Total_MP = Total_Fibers + Total_Fragments,
    Pct_Fibers = round((Total_Fibers / Total_MP) * 100, 1),
    Pct_Fragments = round((Total_Fragments / Total_MP) * 100, 1)
  )

# --- Table 7: Microplastic Color Distribution ---
cat("  7. Microplastic color distribution...\n")
color_stats_comprehensive <- data |>
  filter(!is.na(Species_Color)) |>
  group_by(Species_Color) |>
  summarise(
    Black_n = sum(Black, na.rm = TRUE),
    Blue_n = sum(Blue, na.rm = TRUE),
    Purple_n = sum(Purple, na.rm = TRUE),
    Red_n = sum(Red, na.rm = TRUE),
    White_n = sum(White, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    Total_All_Colors = Black_n + Blue_n + Purple_n + Red_n + White_n,
    Black_pct = round((Black_n / Total_All_Colors) * 100, 1),
    Blue_pct = round((Blue_n / Total_All_Colors) * 100, 1),
    Purple_pct = round((Purple_n / Total_All_Colors) * 100, 1),
    Red_pct = round((Red_n / Total_All_Colors) * 100, 1),
    White_pct = round((White_n / Total_All_Colors) * 100, 1)
  ) |>
  select(Species = Species_Color, 
         Black_n, Black_pct, 
         Blue_n, Blue_pct, 
         Purple_n, Purple_pct, 
         Red_n, Red_pct, 
         White_n, White_pct, 
         Total_All_Colors)

# --- Table 8: Parasite Type Distribution ---
cat("  8. Parasite type distribution (% nematodes vs trematodes)...\n")
parasite_type_percentage <- data |>
  group_by(Species) |>
  summarise(
    Total_Nematods = sum(Nematods, na.rm = TRUE),
    Total_Trematods = sum(Trematods, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    Total_Parasites = Total_Nematods + Total_Trematods,
    Pct_Nematods = round((Total_Nematods / Total_Parasites) * 100, 1),
    Pct_Trematods = round((Total_Trematods / Total_Parasites) * 100, 1)
  )

# --- Table 9: Parasite Descriptive Statistics ---
cat("  9. Parasite descriptive statistics (nematodes, trematodes, totals)...\n")
parasite_stats <- data |>
  group_by(Species) |>
  summarise(
    N = n(),
    Mean_Nematods = round(mean(Nematods, na.rm = TRUE), 1),
    SD_Nematods = round(sd(Nematods, na.rm = TRUE), 1),
    SE_Nematods = round(sd(Nematods, na.rm = TRUE) / sqrt(sum(!is.na(Nematods))), 1),
    Median_Nematods = median(Nematods, na.rm = TRUE),
    Min_Nematods = min(Nematods, na.rm = TRUE),
    Max_Nematods = max(Nematods, na.rm = TRUE),
    Mean_Trematods = round(mean(Trematods, na.rm = TRUE), 1),
    SD_Trematods = round(sd(Trematods, na.rm = TRUE), 1),
    SE_Trematods = round(sd(Trematods, na.rm = TRUE) / sqrt(sum(!is.na(Trematods))), 1),
    Median_Trematods = median(Trematods, na.rm = TRUE),
    Min_Trematods = min(Trematods, na.rm = TRUE),
    Max_Trematods = max(Trematods, na.rm = TRUE),
    Mean_Total_Parasites = round(mean(Total_Parasites, na.rm = TRUE), 1),
    SD_Total_Parasites = round(sd(Total_Parasites, na.rm = TRUE), 1),
    SE_Total_Parasites = round(sd(Total_Parasites, na.rm = TRUE) / sqrt(sum(!is.na(Total_Parasites))), 1),
    Median_Total_Parasites = median(Total_Parasites, na.rm = TRUE),
    Min_Total_Parasites = min(Total_Parasites, na.rm = TRUE),
    Max_Total_Parasites = max(Total_Parasites, na.rm = TRUE),
    .groups = "drop"
  )

# --- Table 10: Total Parasites Descriptive Statistics ---
cat("  10. Total parasites descriptive statistics...\n")
total_parasites_stats <- data |>
  group_by(Species) |>
  summarise(
    N = n(),
    Mean_Total_Parasites = round(mean(Total_Parasites, na.rm = TRUE), 1),
    SD_Total_Parasites = round(sd(Total_Parasites, na.rm = TRUE), 1),
    SE_Total_Parasites = round(sd(Total_Parasites, na.rm = TRUE) / sqrt(sum(!is.na(Total_Parasites))), 1),
    Median_Total_Parasites = median(Total_Parasites, na.rm = TRUE),
    Min_Total_Parasites = min(Total_Parasites, na.rm = TRUE),
    Max_Total_Parasites = max(Total_Parasites, na.rm = TRUE),
    .groups = "drop"
  )

# --- Table 11: Fish Morphometrics ---
cat("  11. Fish morphometrics (length and weight)...\n")
morpho_stats <- data |>
  group_by(Species) |>
  summarise(
    N = n(),
    Mean_Length = round(mean(Total_Length, na.rm = TRUE), 1),
    SD_Length = round(sd(Total_Length, na.rm = TRUE), 1),
    SE_Length = round(sd(Total_Length, na.rm = TRUE) / sqrt(sum(!is.na(Total_Length))), 1),
    Median_Length = median(Total_Length, na.rm = TRUE),
    Min_Length = min(Total_Length, na.rm = TRUE),
    Max_Length = max(Total_Length, na.rm = TRUE),
    Mean_Weight = round(mean(Total_Weight, na.rm = TRUE), 1),
    SD_Weight = round(sd(Total_Weight, na.rm = TRUE), 1),
    SE_Weight = round(sd(Total_Weight, na.rm = TRUE) / sqrt(sum(!is.na(Total_Weight))), 1),
    Median_Weight = median(Total_Weight, na.rm = TRUE),
    Min_Weight = min(Total_Weight, na.rm = TRUE),
    Max_Weight = max(Total_Weight, na.rm = TRUE),
    .groups = "drop"
  )

# -----------------------------------------------------------------
# SECTION 4: EXPORT STATISTICS TO FILES
# -----------------------------------------------------------------

cat("\nExporting statistics to files...\n")

# Create Descriptive_Stats subfolder if it doesn't exist
output_dir <- "output/Script_1"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("Created output directory:", output_dir, "\n")
}

# -----------------------------------------------------------------
# SECTION 4A: EXPORT INDIVIDUAL TXT FILES
# -----------------------------------------------------------------

cat("\nExporting individual TXT files...\n")

# Function to write table to TXT file with proper formatting
write_txt_table <- function(table_num, table_name, df) {
  filename <- file.path(output_dir, sprintf("%02d_%s.txt", table_num, gsub(" ", "_", table_name)))
  cat(sprintf("  Writing Table %d: %s\n", table_num, table_name))
  
  con <- file(filename, "w")
  writeLines("=================================================================", con)
  writeLines(sprintf("TABLE %d: %s", table_num, toupper(table_name)), con)
  writeLines("=================================================================", con)
  writeLines(paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")), con)
  writeLines("", con)
  
  # Write table
  write.table(df, con, sep = "\t", row.names = FALSE, col.names = TRUE, quote = FALSE)
  
  writeLines("", con)
  writeLines("=================================================================", con)
  close(con)
}

# Export each table
write_txt_table(1, "Sample_Size", sample_size)
write_txt_table(2, "Microplastic_Prevalence", prevalence_wide)
write_txt_table(3, "Microplastic_Descriptive_Stats", mp_stats)
write_txt_table(4, "Parasite_Prevalence", parasite_prevalence_wide)
write_txt_table(5, "Combined_MP_Parasite_Prevalence", combined_prevalence_wide)
write_txt_table(6, "Microplastic_Type_Distribution", mp_type_percentage)
write_txt_table(7, "Microplastic_Color_Distribution", color_stats_comprehensive)
write_txt_table(8, "Parasite_Type_Distribution", parasite_type_percentage)
write_txt_table(9, "Parasite_Descriptive_Stats", parasite_stats)
write_txt_table(10, "Total_Parasite_Descriptive_Stats", total_parasites_stats)
write_txt_table(11, "Fish_Morphometrics", morpho_stats)

# -----------------------------------------------------------------
# SECTION 4B: EXPORT MULTI-SHEET EXCEL FILE
# -----------------------------------------------------------------

cat("\nExporting multi-sheet Excel file...\n")

# Create workbook
wb <- createWorkbook()

# Add each table as a separate sheet
cat("  Creating Excel sheets...\n")

addWorksheet(wb, "1_Sample_Size")
writeData(wb, "1_Sample_Size", sample_size)

addWorksheet(wb, "2_MP_Prevalence")
writeData(wb, "2_MP_Prevalence", prevalence_wide)

addWorksheet(wb, "3_MP_Descriptive")
writeData(wb, "3_MP_Descriptive", mp_stats)

addWorksheet(wb, "4_Parasite_Prevalence")
writeData(wb, "4_Parasite_Prevalence", parasite_prevalence_wide)

addWorksheet(wb, "5_Combined_Prevalence")
writeData(wb, "5_Combined_Prevalence", combined_prevalence_wide)

addWorksheet(wb, "6_MP_Type_Distribution")
writeData(wb, "6_MP_Type_Distribution", mp_type_percentage)

addWorksheet(wb, "7_MP_Color")
writeData(wb, "7_MP_Color", color_stats_comprehensive)

addWorksheet(wb, "8_Parasite_Type_Dist")
writeData(wb, "8_Parasite_Type_Dist", parasite_type_percentage)

addWorksheet(wb, "9_Parasite_Descriptive")
writeData(wb, "9_Parasite_Descriptive", parasite_stats)

addWorksheet(wb, "10_Total_Parasite")
writeData(wb, "10_Total_Parasite", total_parasites_stats)

addWorksheet(wb, "11_Morphometrics")
writeData(wb, "11_Morphometrics", morpho_stats)

# Save workbook
excel_file <- file.path(output_dir, "Summary_Statistics_All.xlsx")
saveWorkbook(wb, excel_file, overwrite = TRUE)
cat("  Excel file saved with 11 sheets\n")

# -----------------------------------------------------------------
# SECTION 4C: EXPORT COMBINED CSV FILE
# -----------------------------------------------------------------

cat("\nExporting combined CSV file...\n")

output_file <- file.path(output_dir, "Summary_Statistics_All.csv")

# Open file connection
con <- file(output_file, "w")

# Write header
writeLines("SUMMARY STATISTICS: MICROPLASTICS AND PARASITES IN SARDINELLA SPECIES", con)
writeLines(paste("Generated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S")), con)
writeLines("", con)

# Function to write table with header
write_table_section <- function(section_name, df) {
  writeLines(paste0("=== ", section_name, " ==="), con)
  write.table(df, con, sep = ",", row.names = FALSE, col.names = TRUE, quote = FALSE)
  writeLines("", con)
}

# Write all sections in new order
write_table_section("1. SAMPLE SIZE BY SPECIES", sample_size)
write_table_section("2. MICROPLASTICS PREVALENCE (% individuals with MPs)", prevalence_wide)
write_table_section("3. MICROPLASTICS - FIBERS AND FRAGMENTS (Descriptive Statistics)", mp_stats)
write_table_section("4. PARASITES PREVALENCE (% individuals with parasites)", parasite_prevalence_wide)
write_table_section("5. COMBINED MICROPLASTIC + PARASITE PREVALENCE", combined_prevalence_wide)
write_table_section("6. PERCENTAGE DISTRIBUTION OF FIBERS VS FRAGMENTS", mp_type_percentage)
write_table_section("7. MICROPLASTIC COLOR DISTRIBUTION (All Colors with Counts and %)", color_stats_comprehensive)
write_table_section("8. PERCENTAGE DISTRIBUTION OF NEMATODS VS TREMATODS", parasite_type_percentage)
write_table_section("9. PARASITES - NEMATODS AND TREMATODS (Descriptive Statistics)", parasite_stats)
write_table_section("10. TOTAL PARASITES - DESCRIPTIVE STATISTICS (Nematods + Trematods)", total_parasites_stats)
write_table_section("11. FISH MORPHOMETRICS (Length and Weight)", morpho_stats)

# Close connection
close(con)

# -----------------------------------------------------------------
# SECTION 5: COMPLETION SUMMARY
# -----------------------------------------------------------------

cat("\n")
cat("=================================================================\n")
cat("DESCRIPTIVE STATISTICS EXPORT COMPLETE\n")
cat("=================================================================\n")
cat("Output directory:", output_dir, "\n")
cat("\nFiles created:\n")
cat("  - Summary_Statistics_All.csv (combined file)\n")
cat("  - 11 individual TXT files (01_*.txt through 11_*.txt)\n")
cat("\nStatistics included:\n")
cat("  1. Sample size by species\n")
cat("  2. Microplastic prevalence\n")
cat("  3. Microplastic descriptive statistics\n")
cat("  4. Parasite prevalence\n")
cat("  5. Combined microplastic + parasite prevalence\n")
cat("  6. Microplastic type distribution\n")
cat("  7. Microplastic color distribution\n")
cat("  8. Parasite type distribution\n")
cat("  9. Parasite descriptive statistics\n")
cat("  10. Total parasite descriptive statistics\n")
cat("  11. Fish morphometrics\n")
cat("\nTotal tables exported: 11\n")
cat("\nFiles created:\n")
cat("  - Summary_Statistics_All.xlsx (11 sheets, one per table)\n")
cat("  - Summary_Statistics_All.csv (combined file)\n")
cat("  - 11 individual TXT files (01_*.txt through 11_*.txt)\n")
cat("=================================================================\n")
