df <- read_excel(data_file)

sample_cols <- colnames(df)[!colnames(df) %in% c("MAGs")]
df[sample_cols] <- lapply(df[sample_cols], function(x) {
  x <- as.numeric(x)
  x[is.na(x)] <- 0
  x[x < 1] <- 0
  return(x)
})

abund_mat <- t(as.matrix(df[, sample_cols]))
colnames(abund_mat) <- df$MAGs

set.seed(123)
nmds <- metaMDS(abund_mat, distance = "bray", k = XX, trymax = XX)
stress_val <- nmds$stress
cat("NMDS stress value:", stress_val, "\n")

nmds_df <- as.data.frame(scores(nmds, display = "sites"))
nmds_df$Sample <- rownames(nmds_df)

# Extract Season and Treatment
nmds_df <- nmds_df %>%
  mutate(
    Season = gsub("T.*", "", Sample),
    Treatment = gsub("S.*T", "T", Sample)
  )

get_hull <- function(df, group){
  df %>% group_by({{group}}) %>% slice(chull(NMDS1, NMDS2))
}

hulls_season <- get_hull(nmds_df, Season)
hulls_treatment <- get_hull(nmds_df, Treatment)

build_figure(p_season, "figure_06_season.pdf")
build_figure(p_treatment, "figure_06_treatment.pdf")
