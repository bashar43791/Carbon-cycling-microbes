
df <- read_excel("data/input_00.xlsx")

df_long <- df %>%
  pivot_longer(
    cols = starts_with("S"),
    names_to = "Sample",
    values_to = "Abundance"
  ) %>%
  mutate(
    Season = str_extract(Sample, "^S\\d"),
    Treatment = str_extract(Sample, "T\\d$")
  )

season_summary <- df_long %>%
  group_by(Function, Season) %>%
  summarise(Mean = mean(Abundance), .groups = "drop")

treatment_summary <- df_long %>%
  group_by(Function, Treatment) %>%
  summarise(Mean = mean(Abundance), .groups = "drop")

theme <- theme_minimal(base_size = 14) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_line(color = "grey", linewidth = X),
    axis.title.y = element_blank(),
    axis.title.x = element_blank(),
    axis.text = element_text(size = X, color = "black"),
    strip.text = element_text(size = 14, face = "bold"),
    plot.margin = margin(XXXX),
    legend.position = "none"
  )
plot_fun <- function(summary_data, raw_data, xvar) {
  ggplot() +
    geom_col(
      data = summary_data,
      aes(x = !!sym(xvar), y = Mean, fill = !!sym(xvar)),
      width = 0.7
    ) +
    geom_jitter(
      data = raw_data,
      aes(x = !!sym(xvar), y = Abundance, color = !!sym(xvar)),
      width = 0.15,
      height = 0,
      size = 2,
      alpha = 0.7,
      show.legend = FALSE
    ) +
    facet_wrap(~ Function, nrow = 1, scales = "free_y") +
    scale_fill_brewer(palette = "Set2") +
    scale_color_brewer(palette = "Set2") +
    coord_flip() +
    nature_theme +
    theme(axis.text.x = element_text(angle = 0)) +
    # Add custom x-axis limits per function
    scale_y_continuous(
      limits = c(0, NA),
      expand = expansion(mult = c(0, 0.05))
    ) +
    # Use a function-specific manual override
    ggplot2::facet_wrap(~Function, nrow = 1, scales = "free") +
    # manually set limits per facet
    NULL
}
