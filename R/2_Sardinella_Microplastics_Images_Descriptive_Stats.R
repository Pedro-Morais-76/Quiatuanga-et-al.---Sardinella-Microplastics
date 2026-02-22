# =================================================================
# MICROPLASTICS AND PARASITES VISUALIZATION
# =================================================================
# Author: Pedro Morais
# Date: 2026-02-18
# 
# This script creates a comprehensive 6-panel visualization figure
# showing microplastic and parasite prevalence in Sardinella species.
#
# Figure Panels:
#   A. Prevalence of microplastics (with/without)
#   B. Prevalence of parasites (with/without)
#   C. Prevalence of microplastics + parasites (with both, with one, without both)
#   D. Type of microplastics (fibers vs fragments)
#   E. Color of microplastics (5 color categories)
#   F. Relative abundance of parasites (nematodes vs trematodes)
# =================================================================

# -----------------------------------------------------------------
# SECTION 1: SETUP AND LIBRARIES
# -----------------------------------------------------------------

library(readxl)
library(ggplot2)
library(dplyr)
library(tidyr)
library(gridExtra)
library(grid)

# -----------------------------------------------------------------
# SECTION 2: DATA LOADING AND PREPARATION
# -----------------------------------------------------------------

# Read the data
data <- read_excel("data/raw/Sardinella_Microplastics_Data.xlsx")

# Rename columns for easier reference
colnames(data)[2] <- "Species"
colnames(data)[3] <- "Fibers"
colnames(data)[4] <- "Fragments"
colnames(data)[5] <- "Nematodes"
colnames(data)[6] <- "Trematodes"
colnames(data)[10] <- "Species_Color"
colnames(data)[11] <- "Black"
colnames(data)[12] <- "Blue"
colnames(data)[13] <- "Purple"
colnames(data)[14] <- "Red"
colnames(data)[15] <- "White"

# Replace species codes with full names
data$Species <- ifelse(data$Species == "SA", "S. aurita", "S. maderensis")
data$Species_Color <- ifelse(data$Species_Color == "SA", "S. aurita", "S. maderensis")

# -----------------------------------------------------------------
# SECTION 3: THEME CONFIGURATION AND VISUAL SETTINGS
# -----------------------------------------------------------------

# ---- Common sizes
axis_text_size <- 8
annotation_size <- axis_text_size / .pt

# ---- Margin between color key and legend text (adjust 'l' value here)
legend_text_margin <- margin(l = 0.2, r = 0.2, unit = "pt")

# ---- Custom draw function for circular legend keys
draw_key_circle <- function(data, params, size) {
  grid::circleGrob(
    x = 0.5, y = 0.5,
    r = unit(0.35, "npc"),
    gp = grid::gpar(
      col = data$colour %||% "black",
      fill = alpha(data$fill %||% "grey20", data$alpha %||% 1),
      lwd = (data$linewidth %||% 0.5) * .pt
    )
  )
}

# ---- Common theme settings
base_theme <- theme_classic() +
  theme(
    plot.title = element_text(size = axis_text_size * 0.9, face = "bold", hjust = 0),
    plot.title.position = "plot",
    axis.title.x = element_blank(),
    axis.title.y = element_text(size = axis_text_size * 0.9),
    axis.text = element_text(size = axis_text_size * 0.9),
    axis.text.x = element_text(face = "italic"),
    legend.position = "bottom",
    legend.justification = "center",
    legend.text = element_text(size = 5.8, margin = legend_text_margin),
    legend.key.size = unit(0.3, "cm"),
    legend.key.height = unit(0.3, "cm"),
    legend.key.width = unit(0.3, "cm"),
    legend.spacing.x = unit(0.4, "cm"),
    legend.key.spacing.x = unit(2, "pt"),
    legend.key = element_rect(fill = NA, color = NA)
  )

# -----------------------------------------------------------------
# SECTION 4: PANEL A - MICROPLASTIC PREVALENCE
# -----------------------------------------------------------------

cat("Creating Panel A: Microplastic prevalence...\n")
plot_a_data <- data %>%
  mutate(Has_MP = ifelse((Fibers + Fragments) > 0, "With", "Without")) %>%
  group_by(Species, Has_MP) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(Species) %>%
  mutate(percentage = (count / sum(count)) * 100) %>%
  mutate(pos = cumsum(percentage) - 0.5 * percentage) %>%
  ungroup()

plot_a_totals <- plot_a_data %>%
  group_by(Species) %>%
  summarise(total_n = sum(count), .groups = "drop")

plot_a <- ggplot(plot_a_data, aes(x = Species, y = percentage, fill = Has_MP)) +
  geom_bar(stat = "identity", position = "stack", color = "black", linewidth = 0.3, key_glyph = draw_key_circle) +
  geom_text(data = plot_a_totals, aes(x = Species, y = 105, label = paste0("N= ", total_n)),
            inherit.aes = FALSE, size = annotation_size, fontface = "plain") +
  scale_fill_manual(values = c("With" = "#DB7734", "Without" = "#3498DB")) +
  scale_x_discrete(labels = function(x) parse(text = paste0("italic('", x, "')"))) +
  labs(y = "Percentage (%)", fill = "", title = "A - Prevalence of microplastics") +
  base_theme +
  theme(legend.box.margin = margin(t = -5, b = 0)) +
  guides(fill = guide_legend(override.aes = list(colour = "black")))

# -----------------------------------------------------------------
# SECTION 5: PANEL B - PARASITE PREVALENCE
# -----------------------------------------------------------------

cat("Creating Panel B: Parasite prevalence...\n")
plot_b_data <- data %>%
  mutate(Has_Parasites = ifelse((Nematodes + Trematodes) > 0, "With", "Without")) %>%
  group_by(Species, Has_Parasites) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(Species) %>%
  mutate(percentage = (count / sum(count)) * 100) %>%
  mutate(pos = cumsum(percentage) - 0.5 * percentage) %>%
  ungroup()

plot_b_totals <- plot_b_data %>%
  group_by(Species) %>%
  summarise(total_n = sum(count), .groups = "drop")

plot_b <- ggplot(plot_b_data, aes(x = Species, y = percentage, fill = Has_Parasites)) +
  geom_bar(stat = "identity", position = "stack", color = "black", linewidth = 0.3, key_glyph = draw_key_circle) +
  geom_text(data = plot_b_totals, aes(x = Species, y = 105, label = paste0("N= ", total_n)),
            inherit.aes = FALSE, size = annotation_size, fontface = "plain") +
  scale_fill_manual(values = c("With" = "#DB7734", "Without" = "#3498DB")) +
  scale_x_discrete(labels = function(x) parse(text = paste0("italic('", x, "')"))) +
  labs(fill = "", title = "B - Prevalence of parasites") +
  base_theme +
  theme(axis.title.y = element_blank(),
        legend.box.margin = margin(t = -5, b = 0)) +
  guides(fill = guide_legend(override.aes = list(colour = "black")))

# -----------------------------------------------------------------
# SECTION 6: PANEL C - COMBINED MICROPLASTIC + PARASITE PREVALENCE
# -----------------------------------------------------------------

cat("Creating Panel C: Combined microplastic + parasite prevalence...\n")
plot_c_data <- data %>%
  mutate(
    Has_MP = (Fibers + Fragments) > 0,
    Has_Parasites = (Nematodes + Trematodes) > 0,
    Category = case_when(
      Has_MP & Has_Parasites ~ "With both",
      !Has_MP & !Has_Parasites ~ "Without both",
      TRUE ~ "With one"
    )
  ) %>%
  group_by(Species, Category) %>%
  summarise(count = n(), .groups = "drop") %>%
  group_by(Species) %>%
  mutate(percentage = (count / sum(count)) * 100) %>%
  mutate(pos = cumsum(percentage) - 0.5 * percentage) %>%
  ungroup()

plot_c_totals <- plot_c_data %>%
  group_by(Species) %>%
  summarise(total_n = sum(count), .groups = "drop")

plot_c <- ggplot(plot_c_data, aes(x = Species, y = percentage, fill = Category)) +
  geom_bar(stat = "identity", position = "stack", color = "black", linewidth = 0.3, key_glyph = draw_key_circle) +
  geom_text(data = plot_c_totals, aes(x = Species, y = 105, label = paste0("N= ", total_n)),
            inherit.aes = FALSE, size = annotation_size, fontface = "plain") +
  scale_fill_manual(values = c("With both" = "#DB7734", "With one" = "#9C81C6", "Without both" = "#3498DB")) +
  scale_x_discrete(labels = function(x) parse(text = paste0("italic('", x, "')"))) +
  labs(fill = "", title = "C. Prevalence of microplastics+parasites") +
  base_theme +
  theme(axis.title.y = element_blank(),
        legend.box.margin = margin(t = -5, b = 0)) +
  guides(fill = guide_legend(override.aes = list(colour = "black")))

# -----------------------------------------------------------------
# SECTION 7: PANEL D - MICROPLASTIC TYPE (FIBERS VS FRAGMENTS)
# -----------------------------------------------------------------

cat("Creating Panel D: Microplastic type...\n")
plot_d_data <- data %>%
  group_by(Species) %>%
  summarise(
    Fibers = sum(Fibers, na.rm = TRUE),
    Fragments = sum(Fragments, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Total = Fibers + Fragments) %>%
  mutate(
    Fibers_pct = (Fibers / Total) * 100,
    Fragments_pct = (Fragments / Total) * 100,
    Fibers_count = Fibers,
    Fragments_count = Fragments
  ) %>%
  select(Species, Fibers_pct, Fragments_pct, Fibers_count, Fragments_count) %>%
  pivot_longer(cols = c(Fibers_pct, Fragments_pct), names_to = "Type", values_to = "Percentage") %>%
  mutate(
    Type_clean = gsub("_pct", "", Type),
    Count = ifelse(grepl("Fibers", Type), Fibers_count, Fragments_count)
  ) %>%
  group_by(Species) %>%
  mutate(pos = cumsum(Percentage) - 0.5 * Percentage) %>%
  ungroup()

plot_d_totals <- plot_d_data %>%
  group_by(Species) %>%
  summarise(total_n = sum(Count), .groups = "drop") %>%
  distinct()

plot_d <- ggplot(plot_d_data, aes(x = Species, y = Percentage, fill = Type_clean)) +
  geom_bar(stat = "identity", position = "stack", color = "black", linewidth = 0.3, key_glyph = draw_key_circle) +
  geom_text(data = plot_d_totals, aes(x = Species, y = 105, label = paste0("N= ", total_n)),
            inherit.aes = FALSE, size = annotation_size, fontface = "plain") +
  scale_fill_manual(values = c("Fibers" = "#DB7734", "Fragments" = "#3498DB")) +
  scale_x_discrete(labels = function(x) parse(text = paste0("italic('", x, "')"))) +
  labs(y = "Percentage (%)", fill = "", title = "D - Type of microplastics") +
  base_theme +
  theme(legend.box.margin = margin(t = -5, b = 0)) +
  guides(fill = guide_legend(override.aes = list(colour = "black")))

# -----------------------------------------------------------------
# SECTION 8: PANEL E - MICROPLASTIC COLOR DISTRIBUTION
# -----------------------------------------------------------------

cat("Creating Panel E: Microplastic colors...\n")
plot_e_data <- data %>%
  filter(!is.na(Species_Color)) %>%
  group_by(Species_Color) %>%
  summarise(
    Black = sum(Black, na.rm = TRUE),
    Blue = sum(Blue, na.rm = TRUE),
    Purple = sum(Purple, na.rm = TRUE),
    Red = sum(Red, na.rm = TRUE),
    White = sum(White, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Total = Black + Blue + Purple + Red + White) %>%
  mutate(
    Black_pct = (Black / Total) * 100,
    Blue_pct = (Blue / Total) * 100,
    Purple_pct = (Purple / Total) * 100,
    Red_pct = (Red / Total) * 100,
    White_pct = (White / Total) * 100
  ) %>%
  select(Species_Color, Black_pct, Blue_pct, Purple_pct, Red_pct, White_pct,
         Black, Blue, Purple, Red, White) %>%
  pivot_longer(cols = c(Black_pct, Blue_pct, Purple_pct, Red_pct, White_pct),
               names_to = "Color", values_to = "Percentage") %>%
  mutate(
    Color_clean = gsub("_pct", "", Color),
    Count = case_when(
      Color == "Black_pct" ~ Black,
      Color == "Blue_pct" ~ Blue,
      Color == "Purple_pct" ~ Purple,
      Color == "Red_pct" ~ Red,
      Color == "White_pct" ~ White
    )
  ) %>%
  group_by(Species_Color) %>%
  mutate(pos = cumsum(Percentage) - 0.5 * Percentage) %>%
  ungroup()

plot_e_totals <- plot_e_data %>%
  group_by(Species_Color) %>%
  summarise(total_n = sum(Count), .groups = "drop") %>%
  distinct()

plot_e <- ggplot(plot_e_data, aes(x = Species_Color, y = Percentage, fill = Color_clean)) +
  geom_bar(stat = "identity", position = "stack", color = "black", linewidth = 0.3, key_glyph = draw_key_circle) +
  geom_text(data = plot_e_totals, aes(x = Species_Color, y = 105, label = paste0("N= ", total_n)),
            inherit.aes = FALSE, size = annotation_size, fontface = "plain") +
  scale_fill_manual(
    values = c(
      "Black" = "black",
      "Blue" = "#3498DB",
      "Purple" = "#9C81C6",
      "Red" = "#FF6962",
      "White" = "white"
    ),
    breaks = c("Black", "Blue", "Purple", "Red", "White")
  ) +
  scale_x_discrete(labels = function(x) parse(text = paste0("italic('", x, "')"))) +
  labs(fill = "", title = "E - Color of microplastics") +
  base_theme +
  theme(axis.title.y = element_blank(),
        legend.box.margin = margin(t = -8, b = 0)) +
  guides(fill = guide_legend(override.aes = list(colour = "black"), nrow = 1, byrow = TRUE))

# -----------------------------------------------------------------
# SECTION 9: PANEL F - PARASITE TYPE (NEMATODES VS TREMATODES)
# -----------------------------------------------------------------

cat("Creating Panel F: Parasite types...\n")
plot_f_data <- data %>%
  group_by(Species) %>%
  summarise(
    Nematodes = sum(Nematodes, na.rm = TRUE),
    Trematodes = sum(Trematodes, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(Total = Nematodes + Trematodes) %>%
  mutate(
    Nematodes_pct = (Nematodes / Total) * 100,
    Trematodes_pct = (Trematodes / Total) * 100,
    Nematodes_count = Nematodes,
    Trematodes_count = Trematodes
  ) %>%
  select(Species, Nematodes_pct, Trematodes_pct, Nematodes_count, Trematodes_count) %>%
  pivot_longer(cols = c(Nematodes_pct, Trematodes_pct), names_to = "Parasite", values_to = "Percentage") %>%
  mutate(
    Parasite_clean = gsub("_pct", "", Parasite),
    Count = ifelse(grepl("Nematodes", Parasite), Nematodes_count, Trematodes_count)
  ) %>%
  group_by(Species) %>%
  mutate(pos = cumsum(Percentage) - 0.5 * Percentage) %>%
  ungroup()

plot_f_totals <- plot_f_data %>%
  group_by(Species) %>%
  summarise(total_n = sum(Count), .groups = "drop") %>%
  distinct()

plot_f <- ggplot(plot_f_data, aes(x = Species, y = Percentage, fill = Parasite_clean)) +
  geom_bar(stat = "identity", position = "stack", color = "black", linewidth = 0.3, key_glyph = draw_key_circle) +
  geom_text(data = plot_f_totals, aes(x = Species, y = 105, label = paste0("N= ", total_n)),
            inherit.aes = FALSE, size = annotation_size, fontface = "plain") +
  scale_fill_manual(values = c("Nematodes" = "#DB7734", "Trematodes" = "#3498DB")) +
  scale_x_discrete(labels = function(x) parse(text = paste0("italic('", x, "')"))) +
  labs(fill = "", title = "F - Relative abundance of parasites") +
  base_theme +
  theme(axis.title.y = element_blank(),
        legend.box.margin = margin(t = -8, b = 0)) +
  guides(fill = guide_legend(override.aes = list(colour = "black")))

# -----------------------------------------------------------------
# SECTION 10: COMBINE PANELS AND EXPORT FIGURE
# -----------------------------------------------------------------

cat("Combining panels and exporting figure...\n")
output_dir <- "output/Script_2"
if (!dir.exists(output_dir)) {
  dir.create(output_dir, recursive = TRUE)
  cat("Created output directory:", output_dir, "\n")
}
output_path <- file.path(output_dir, "microplastics_parasites_6_panels.tiff")

tiff(output_path, 
     width = 15.5, 
     height = 16, 
     units = "cm", 
     res = 300,
     compression = "lzw")

grid.arrange(plot_a, plot_b, plot_c, plot_d, plot_e, plot_f, 
             ncol = 3, nrow = 2,
             padding = unit(0.1, "line"))

dev.off()

cat("\n")
cat("=================================================================\n")
cat("FIGURE EXPORT COMPLETE\n")
cat("=================================================================\n")
cat("Output file:", output_path, "\n")
cat("Dimensions: 15.5 cm (width) x 16 cm (height)\n")
cat("Resolution: 300 dpi\n")
cat("Format: TIFF with LZW compression\n")
cat("=================================================================\n")


# End of script