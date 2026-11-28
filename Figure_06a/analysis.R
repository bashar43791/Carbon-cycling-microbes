
data_file <- "data/input_00.xlsx"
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
rownames(abund_mat) <- sample_cols  # samples as row names

shannon <- diversity(abund_mat, index = "shannon")        
simpson <- diversity(abund_mat, index = "simpson")        
richness <- specnumber(abund_mat)                        

alpha_df <- data.frame(
  Sample = rownames(abund_mat),
  Shannon = shannon,
  Simpson = simpson,
  Richness = richness
)

alpha_df <- alpha_df %>%
  mutate(
    Season = gsub("T.*", "", Sample),
    Treatment = gsub("S.*T", "T", Sample)
  )

build_figure(p_shannon_season, "figure_06_season.pdf")
build_figure(p_shannon_treatment, "figure_06_treatment.pdf")
