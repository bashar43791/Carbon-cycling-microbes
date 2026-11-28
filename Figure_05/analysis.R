data <- read_excel("data/input_00.xlsx")

sankey_data <- data %>%
  group_by(Function, gene, Class) %>%
  summarise(value = n(), .groups = "drop")

fg_lines <- sankey_data %>%
  mutate(line = paste0(Function, " [", value, "] ", gene_clean)) %>%
  pull(line)

gc_lines <- sankey_data %>%
  mutate(line = paste0(gene_clean, " [", value, "] ", Class_clean)) %>%
  pull(line)


