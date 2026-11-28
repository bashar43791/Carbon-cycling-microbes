df <- read_excel(data_path)

df <- df %>%
  pivot_longer(-c(Genes, Function), names_to = "Sample", values_to = "Abundance") %>%
  mutate(
    Season = str_extract(Sample, "S\\d+"),
    Treatment = str_extract(Sample, "T\\d+")
  )

long_df <- df %>%
  group_by(Genes) %>%
  mutate(Abundance_z = scale(Abundance)) %>%
  ungroup()

functions <- unique(long_df$Function)
umap_list <- list()

for (fun in functions) {
  
  df_fun <- long_df %>% filter(Function == fun)
  
  df_fun_agg <- df_fun %>%
    group_by(Sample, Genes) %>%
    summarise(Abundance = mean(Abundance_z, na.rm = TRUE), .groups="drop")
  
  mat <- df_fun_agg %>%
    pivot_wider(names_from = Genes, values_from = Abundance, values_fill = 0) %>%
    column_to_rownames("Sample") %>%
    as.matrix()
  
  set.seed(123)
  umap_res <- umap(mat, n_neighbors = 15, min_dist = 0.1)
  
  umap_df <- as.data.frame(umap_res)
  colnames(umap_df) <- c("UMAP1", "UMAP2")
  umap_df$Sample <- rownames(umap_df)
  umap_df$Function <- fun
  
  meta <- df_fun %>% select(Sample, Season, Treatment) %>% distinct()
  umap_df <- left_join(umap_df, meta, by = "Sample")
  
  umap_list[[fun]] <- umap_df
}

umap_all <- bind_rows(umap_list)

cluster_list <- list()
for (fun in functions) {
  
  df_fun <- long_df %>% filter(Function == fun)
  
  df_fun_agg <- df_fun %>%
    group_by(Sample, Genes) %>%
    summarise(Abundance = mean(Abundance_z, na.rm=TRUE), .groups="drop")
  
  mat <- df_fun_agg %>%
    pivot_wider(names_from = Genes, values_from = Abundance, values_fill = 0) %>%
    column_to_rownames("Sample") %>%
    as.matrix()
  
  mat_scaled <- scale(mat)
  set.seed(123)
  km <- kmeans(mat_scaled, centers = 3)
  
  cluster_df <- tibble(
    Sample = rownames(mat_scaled),
    Cluster = factor(km$cluster),
    Function = fun
  )
  
  meta <- df_fun %>% select(Sample, Season, Treatment) %>% distinct()
  cluster_df <- left_join(cluster_df, meta, by = "Sample")
  
  cluster_list[[fun]] <- cluster_df
}

cluster_all <- bind_rows(cluster_list)

umap_cluster <- umap_all %>%
  left_join(cluster_all %>% select(Sample, Function, Cluster), by = c("Sample", "Function"))

# Shape values for functions
shape_vals <- c(
  "CO₂ fixation" = 16,
  "CO₂ production" = 17,
  "Methanogenesis" = 15,
  "Methane oxidation" = 18
)


# Figure export through the shared helper
build_figure(combined, "figure_03.pdf")
