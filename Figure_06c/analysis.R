data <- read_excel("data/input_00.xlsx")

data_long <- data %>%
  pivot_longer(
    cols = -Class,
    names_to = "Sample",
    values_to = "Abundance"
  ) %>%
  mutate(
    Season = str_extract(Sample, "S\\d+"),
    Treatment = str_extract(Sample, "T\\d+")
  )

data_rel <- data_long %>%
  group_by(Sample) %>%
  mutate(RelAbundance = Abundance / sum(Abundance) * 100) %>%
  ungroup()

season_plot_data <- data_rel %>%
  group_by(Season, Class) %>%
  summarise(RelAbundance = mean(RelAbundance), .groups = "drop")

treatment_plot_data <- data_rel %>%
  group_by(Treatment, Class) %>%
  summarise(RelAbundance = mean(RelAbundance), .groups = "drop")

p_season <- ggplot(season_plot_data, aes(x = Season, y = RelAbundance, fill = Class)) +
  geom_bar(stat = "identity", color = "XX", linewidth = XX, width = X) +  # thin white borders
  ylab("Relative Abundance (%)") +
  xlab("Season") +
  scale_fill_manual(values = palette) +
  theme_classic(base_size = X) +
  theme(
    axis.text.x = element_text(angle = X, hjust = X),
    legend.position = "right",
    legend.title = element_text(size = X),
    legend.text = element_text(size = X),
    panel.background = element_rect(fill = "white", color = NA),
    plot.background = element_rect(fill = "white", color = NA)
  )

build_figure(fig, "figure_06.pdf")
