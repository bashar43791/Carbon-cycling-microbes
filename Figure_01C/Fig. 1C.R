
library(readxl)
library(tidyverse)
library(circlize)

mw <- read_excel("data/input")

mat_left <- mw %>%
    column_to_rownames("Function") %>%
    as.matrix()

# Blue-white gradient
col_fun_left <- colorRamp2(
    seq(min(mat_left), max(mat_left), length.out = 5),
    c("#f7fbff", "#c6dbef", "#6baed6", "#3182bd", "#08519c")
)

# Draw heatmaps
draw(ht_left + ht_right, heatmap_legend_side = "right")

# Figure export through the shared helper
build_figure(function() ComplexHeatmap::draw(ht_left + ht_right), "figure_01.pdf")
