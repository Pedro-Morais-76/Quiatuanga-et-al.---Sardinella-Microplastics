# =======================================================================
# MICROPLASTICS AND PARASITES -  BOX PLOT VISUALIZATION - 8-PANEL FIGURE
# =======================================================================
# Author: Pedro Morais
# Date: 2026-02-19
#
# This script creates an 8-panel box plot figure (4 rows x 2 columns)
# comparing morphometrics, microplastic, and parasite distributions
# between two Sardinella species.
#
# Figure Layout (Left = S. aurita, Right = S. maderensis):
#   Row 1 (A, B): Total length (cm)
#   Row 2 (C, D): Total weight (g)
#   Row 3 (E, F): Microplastics (Fibers, Fragments, Total)
#   Row 4 (G, H): Parasites (Nematodes, Trematodes, Total)
#
# Box plots show: median (center line), 25th/75th percentiles (box),
#                 1.5 x IQR (whiskers), outliers beyond whiskers
# =================================================================

# -----------------------------------------------------------------
# SECTION 1: SETUP AND LIBRARIES
# -----------------------------------------------------------------

library(readxl)
library(ggplot2)
library(ggtext)
library(dplyr)
library(tidyr)
library(gridExtra)
library(gtable)
library(grid)

# -----------------------------------------------------------------
# SECTION 2: DATA LOADING AND PREPARATION
# -----------------------------------------------------------------

cat("Loading data...\n")

data <- read_excel("data/raw/Sardinella_Microplastics_Data.xlsx")

colnames(data)[2] <- "Species"
colnames(data)[3] <- "Fibers"
colnames(data)[4] <- "Fragments"
colnames(data)[5] <- "Nematodes"
colnames(data)[6] <- "Trematodes"

data$Species <- ifelse(data$Species == "SA", "S. aurita", "S. maderensis")

data <- data |>
  mutate(
    Total_MP        = Fibers + Fragments,
    Total_Parasites = Nematodes + Trematodes
  )

sa <- data |> filter(Species == "S. aurita")
sm <- data |> filter(Species == "S. maderensis")

# -----------------------------------------------------------------
# SECTION 3: THEME CONFIGURATION AND VISUAL SETTINGS
# -----------------------------------------------------------------

axis_text_size <- 8

# Panel label size in mm for annotate/textGrob
label_size <- axis_text_size * 1.8 / ggplot2::.pt

# Base theme.
# - Panel letters placed via annotation_custom() in NPC coordinates so
#   they always land at the same visual position regardless of data range.
# - Y-axis title centered (hjust = 0.5, vjust = 0.5).
# - plot.margin: top, right, bottom, left
box_theme <- theme_classic() +
  theme(
    plot.title   = element_blank(),
    axis.title.x = element_blank(),
    axis.title.y = element_text(size = axis_text_size * 0.85,
                                hjust = 0.5, vjust = 0.5),
    axis.text    = element_text(size = axis_text_size * 0.85),
    axis.text.y  = element_text(hjust = 1, margin = margin(r = 2)),
    plot.margin  = unit(c(0.2, 0.2, 0.2, 0.2), "cm")
  )

fill_sa <- "#3498DB"
fill_sm <- "#E74C3C"
no_ylab <- theme(axis.title.y = element_blank())

# -----------------------------------------------------------------
# SECTION 4: SHARED Y-AXIS LIMITS PER ROW
# -----------------------------------------------------------------

cat("Calculating shared axis limits...\n")

len_range <- range(c(sa$Total_Length, sm$Total_Length), na.rm = TRUE)
len_lim   <- c(floor(len_range[1]) - 1, ceiling(len_range[2]) + 1)

wt_range <- range(c(sa$Total_Weight, sm$Total_Weight), na.rm = TRUE)
wt_lim   <- c(floor(wt_range[1] / 10) * 10 - 10, ceiling(wt_range[2] / 10) * 10 + 10)

mp_max <- max(c(sa$Fibers, sa$Fragments, sa$Total_MP,
                sm$Fibers, sm$Fragments, sm$Total_MP), na.rm = TRUE)
mp_lim <- c(-0.5, mp_max + 1)

par_max <- max(c(sa$Nematodes, sa$Trematodes, sa$Total_Parasites,
                 sm$Nematodes, sm$Trematodes, sm$Total_Parasites), na.rm = TRUE)
par_lim <- c(-0.5, par_max + 2)

# -----------------------------------------------------------------
# SECTION 5: PREPARE LONG-FORMAT DATA FOR MULTI-CATEGORY PLOTS
# -----------------------------------------------------------------

cat("Preparing data for box plots...\n")

mp_long <- data |>
  select(Species, Fibers, Fragments, Total_MP) |>
  pivot_longer(cols = c(Fibers, Fragments, Total_MP),
               names_to = "Type", values_to = "Value") |>
  mutate(Type = factor(Type,
                       levels = c("Fibers", "Fragments", "Total_MP"),
                       labels = c("Fibers", "Fragments", "Total")))

par_long <- data |>
  select(Species, Nematodes, Trematodes, Total_Parasites) |>
  pivot_longer(cols = c(Nematodes, Trematodes, Total_Parasites),
               names_to = "Type", values_to = "Value") |>
  mutate(Type = factor(Type,
                       levels = c("Nematodes", "Trematodes", "Total_Parasites"),
                       labels = c("Nematodes", "Trematodes", "Total")))

# -----------------------------------------------------------------
# SECTION 6: HELPER FUNCTIONS
# -----------------------------------------------------------------

# add_label(): bold panel letter at top-left of the plot area using
# NPC coordinates (always 2% from left, 98% from top), so the label
# position is identical across all panels regardless of data range.
add_label <- function(p, label) {
  p + annotation_custom(
    grob = textGrob(label,
                    x = unit(0.02, "npc"), y = unit(0.98, "npc"),
                    hjust = 0, vjust = 1,
                    gp = gpar(fontsize = axis_text_size * 0.85,
                              fontface = "bold")),
    xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf
  )
}

# Single-variable boxplot (rows 1-2: length, weight)
make_single_box <- function(df, yvar, ylabel, fill_col, ylim) {
  fc <- fill_col
  df <- df |> filter(!is.na(.data[[yvar]]))
  ggplot(df, aes(x = "", y = .data[[yvar]])) +
    geom_boxplot(fill = fc, color = "black", linewidth = 0.3,
                 width = 0.4, outlier.shape = 21, outlier.fill = fc,
                 outlier.size = 1, outlier.stroke = 0.3) +
    coord_cartesian(xlim = c(0.4, 1.6), ylim = ylim) +
    labs(y = ylabel) +
    box_theme
}

# Multi-category boxplot (rows 3-4: microplastics, parasites)
make_multi_box <- function(df, sp, ylabel, fill_col, ylim) {
  fc <- fill_col
  df_sp <- df |> filter(Species == sp)
  ggplot(df_sp, aes(x = Type, y = Value)) +
    geom_boxplot(fill = fc, color = "black", linewidth = 0.3,
                 width = 0.6, outlier.shape = 21, outlier.fill = fc,
                 outlier.size = 1, outlier.stroke = 0.3) +
    coord_cartesian(ylim = ylim) +
    labs(y = ylabel) +
    box_theme
}

# -----------------------------------------------------------------
# SECTION 7: CREATE PANELS
# -----------------------------------------------------------------

cat("Creating panels...\n")

# Row 1: Length
cat("  Row 1: Length...\n")
p1_sa <- add_label(make_single_box(sa, "Total_Length", "Total length (cm)", fill_sa, len_lim), "A")
p1_sm <- add_label(make_single_box(sm, "Total_Length", "Total length (cm)", fill_sm, len_lim) + no_ylab, "B")

# Row 2: Weight
cat("  Row 2: Weight...\n")
p2_sa <- add_label(make_single_box(sa, "Total_Weight", "Total weight (g)", fill_sa, wt_lim), "C")
p2_sm <- add_label(make_single_box(sm, "Total_Weight", "Total weight (g)", fill_sm, wt_lim) + no_ylab, "D")

# Row 3: Microplastics
cat("  Row 3: Microplastics...\n")
p3_sa <- add_label(make_multi_box(mp_long, "S. aurita",     "Count", fill_sa, mp_lim), "E")
p3_sm <- add_label(make_multi_box(mp_long, "S. maderensis", "Count", fill_sm, mp_lim) + no_ylab, "F")

# Row 4: Parasites
cat("  Row 4: Parasites...\n")
p4_sa <- add_label(make_multi_box(par_long, "S. aurita",     "Count", fill_sa, par_lim), "G")
p4_sm <- add_label(make_multi_box(par_long, "S. maderensis", "Count", fill_sm, par_lim) + no_ylab, "H")

# -----------------------------------------------------------------
# SECTION 8: COLUMN HEADERS
# -----------------------------------------------------------------

# Single-line header: scientific name with authority, bold and italic.
# Centered over the plot area (not the full column) by computing
# an offset from the asymmetry between left and right fixed margins.
make_centered_header <- function(species, authority, offset_cm) {
  gTree(children = gList(
    textGrob(bquote(paste(bolditalic(.(species)), " ", bold(.(authority)))),
             x = unit(0.5, "npc") + unit(offset_cm, "cm"),
             y = unit(0.5, "npc"),
             gp = gpar(fontsize = axis_text_size * 0.95))
  ))
}

# -----------------------------------------------------------------
# SECTION 9: EQUALIZE PANEL WIDTHS AND ASSEMBLE
# -----------------------------------------------------------------

cat("Equalizing panel widths and assembling figure...\n")

# Convert all panels to gtables
gt_list <- list(
  ggplotGrob(p1_sa), ggplotGrob(p1_sm),
  ggplotGrob(p2_sa), ggplotGrob(p2_sm),
  ggplotGrob(p3_sa), ggplotGrob(p3_sm),
  ggplotGrob(p4_sa), ggplotGrob(p4_sm)
)

left_panels  <- gt_list[c(1, 3, 5, 7)]
right_panels <- gt_list[c(2, 4, 6, 8)]

# Find the maximum width for each column element across all rows.
# This forces ALL left-column panels (and all right-column panels)
# to reserve the same horizontal space for y-axis labels, ticks, title,
# and margins — so the plot areas are all the same width.
max_widths_left <- left_panels[[1]]$widths
for (g in left_panels[-1]) {
  max_widths_left <- unit.pmax(max_widths_left, g$widths)
}
max_widths_right <- right_panels[[1]]$widths
for (g in right_panels[-1]) {
  max_widths_right <- unit.pmax(max_widths_right, g$widths)
}

for (i in seq_along(left_panels)) {
  left_panels[[i]]$widths  <- max_widths_left
  right_panels[[i]]$widths <- max_widths_right
  # Equalize heights within each row pair
  max_h <- unit.pmax(left_panels[[i]]$heights, right_panels[[i]]$heights)
  left_panels[[i]]$heights  <- max_h
  right_panels[[i]]$heights <- max_h
}

# Compute header centering offsets from panel margin asymmetry.
# Panel is in column 7 of each gtable; columns 1-6 are left of panel, 8-13 right.
left_fixed_L  <- sum(grid::convertWidth(max_widths_left[1:6], "cm", valueOnly = TRUE))
left_fixed_R  <- sum(grid::convertWidth(max_widths_left[8:13], "cm", valueOnly = TRUE))
right_fixed_L <- sum(grid::convertWidth(max_widths_right[1:6], "cm", valueOnly = TRUE))
right_fixed_R <- sum(grid::convertWidth(max_widths_right[8:13], "cm", valueOnly = TRUE))

grob_header_sa <- make_centered_header("Sardinella aurita", "Valenciennes, 1847",
                                       (left_fixed_L - left_fixed_R) / 2)
grob_header_sm <- make_centered_header("Sardinella maderensis", "(R. T. Lowe, 1838)",
                                       (right_fixed_L - right_fixed_R) / 2)

# -----------------------------------------------------------------
# SECTION 10: EXPORT FIGURE
# -----------------------------------------------------------------

cat("Exporting figure...\n")

output_dir  <- "output/Script_3"
output_path <- file.path(output_dir, "boxplots_length_weight_microp_parasites.tiff")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

tiff(output_path, width = 12.4, height = 14, units = "cm",
     res = 300, compression = "lzw")

grid.arrange(
  grob_header_sa, grob_header_sm,
  left_panels[[1]], right_panels[[1]],
  left_panels[[2]], right_panels[[2]],
  left_panels[[3]], right_panels[[3]],
  left_panels[[4]], right_panels[[4]],
  ncol = 2,
  heights = c(0.25, 1, 1, 1, 1),
  padding = unit(0.3, "line")
)

dev.off()

cat("\n=================================================================\n")
cat("FIGURE EXPORT COMPLETE\n")
cat("=================================================================\n")
cat("Output file:", output_path, "\n")
cat("Dimensions:  12.4 cm x 14 cm @ 300 dpi\n")
cat("Format:      TIFF with LZW compression\n")
cat("=================================================================\n")
