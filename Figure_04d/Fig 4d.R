df <- read_excel(gene_path)

df_long <- df %>%
  pivot_longer(cols = starts_with("S"), names_to = "Sample", values_to = "Abundance") %>%
  mutate(
    Season = str_extract(Sample, "^S\\d"),
    Treatment = str_extract(Sample, "T\\d$")
  )

axis_limits <- tibble(
  Function = c("CO2 fixation", "CO2 production", "Methane oxidation", "Methane production"),
  )

ratio_summary <- df_long %>%
  filter(Function %in% c("CO2 fixation","CO2 production","Methane oxidation","Methane production")) %>%
  group_by(Season, Treatment, Function) %>%
  summarise(Total=sum(Abundance, na.rm=TRUE), .groups="drop") %>%
  pivot_wider(names_from=Function, values_from=Total) %>%
  mutate(CO2_ratio=`CO2 production`/`CO2 fixation`,
         Methane_ratio=`Methane production`/`Methane oxidation`)

ratio_season <- ratio_summary %>%
  group_by(Season) %>%
  summarise(
    CO2_mean=mean(CO2_ratio, na.rm=TRUE),
    CO2_sd=sd(CO2_ratio, na.rm=TRUE),
    Methane_mean=mean(Methane_ratio, na.rm=TRUE),
    Methane_sd=sd(Methane_ratio, na.rm=TRUE),
    .groups="drop"
  ) %>% pivot_longer(cols=-Season, names_to=c("Type",".value"), names_sep="_")

ratio_treatment <- ratio_summary %>%
  group_by(Treatment) %>%
  summarise(
    CO2_mean=mean(CO2_ratio, na.rm=TRUE),
    CO2_sd=sd(CO2_ratio, na.rm=TRUE),
    Methane_mean=mean(Methane_ratio, na.rm=TRUE),
    Methane_sd=sd(Methane_ratio, na.rm=TRUE),
    .groups="drop"
  ) %>% pivot_longer(cols=-Treatment, names_to=c("Type",".value"), names_sep="_")

plot_ratio_line <- function(ratio_data, xvar, title_text){
  ggplot(ratio_data, aes(x=!!sym(xvar), y=mean, group=Type, color=Type, fill=Type)) +
    geom_line(size=1.2) + geom_point(size=4) +
    geom_ribbon(aes(ymin=mean-sd, ymax=mean+sd), alpha=0.2, color=NA) +
    scale_color_manual(values=c("CO2"="darkred","Methane"="darkblue")) +
    scale_fill_manual(values=c("CO2"="red","Methane"="blue")) +
    nature_theme + ggtitle(title_text) +
    theme(
      legend.position="right",
      legend.title=element_text(size=14, face="bold"),
      legend.text=element_text(size=13)
    )
}

build_figure(final_plot, "figure_04.pdf")
