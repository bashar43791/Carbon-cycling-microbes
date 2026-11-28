library(circlize)
library(grid)
library(ggplot2)

mw <- read_excel("data/input")

mat_left <- mw %>% column_to_rownames("Function") %>% as.matrix()
mat_right <- contrib %>%
  pivot_longer(-Class, names_to = "Function", values_to = "Value") %>%
  pivot_wider(names_from = Class, values_from = Value) %>%
  column_to_rownames("Function") %>% as.matrix()

common_functions <- intersect(rownames(mat_left), rownames(mat_right))
mat_left <- mat_left[common_functions, ]
mat_right <- mat_right[common_functions, ]

col_fun_left <- colorRamp2
col_fun_right <- colorRamp2

ht_left <- Heatmap(
  mat_left, name = "MW / MAGs",
  col = col_fun_left,
  cluster_rows = FALSE, cluster_columns = FALSE,
  width = unit(X, "cm"), height = unit(0.5*nrow(mat_left), "cm"),
  row_names_gp = gpar(fontsize = X, fontface = "bold"),
  column_names_gp = gpar(fontsize = X),
  border = TRUE,
  cell_fun = function(j, i, x, y, w, h, fill) {
    grid.rect(x, y, w, h, gp=gpar(col="grey50", fill=NA))
    grid.text(round(mat_left[i,j],X), x, y, gp=gpar(fontsize=9))
  }
)


ht_right <- Heatmap(
  mat_right, name = "Contribution (%)",
  col = col_fun_right,
  cluster_rows = FALSE, cluster_columns = FALSE,
  width = unit(X, "cm"), height = unit(0.5*nrow(mat_right), "cm"),
  row_names_gp = gpar(fontsize=11),
  column_names_rot = X,
  column_names_gp = gpar(fontsize=10),
  border = TRUE,
  cell_fun = function(j, i, x, y, w, h, fill) {
    grid.rect(x, y, w, h, gp=gpar(col="grey", fill=NA))
    grid.text(round(mat_right[i,j],1), x, y, gp=gpar(fontsize=7))
  }
)



df <- read_xlsx("data/input")
long_df <- df %>%
  pivot_longer(cols=-all_of(c(fun_col,mod_col)), names_to="Taxa", values_to="Value")

long_df$Taxa <- factor(long_df$Taxa, levels = colnames(df)[!(colnames(df) %in% c(fun_col,mod_col))])
long_df[[mod_col]] <- factor(long_df[[mod_col]], levels = unique(df[[mod_col]]))

long_df$FunctionShort <- factor(long_df$FunctionShort, levels=c("CP","CF","MTG","MTP"))

p_panelB <- ggplot(long_df, aes(x=!!sym(mod_col), y=Taxa, fill=factor(Value))) +
  geom_tile(color="grey", size=X, height=X) +
  scale_fill_manual(values=c("0"="white","1"="#00FF00"), name="Presence") +
  facet_wrap(vars(FunctionShort), ncol=4, scales="free_x") +
  xlab("KEGG module") +
  theme_minimal(base_size=X) +
  theme(
       strip.text=element_text(face="bold", size=11, color="black"),
    legend.position="right",
    legend.text=element_text(color="black"),
    legend.title=element_text(color="black")
  )
g_panelB <- ggplotGrob(p_panelB)

grid.newpage()
pushViewport(viewport(layout=grid.layout(1, 2, widths=unit(c(X,X), "npc")))) 

pushViewport(viewport(layout.pos.row=X, layout.pos.col=X))
draw(ht_left + ht_right, newpage=FALSE, heatmap_legend_side="bottom")
upViewport()

pushViewport(viewport(layout.pos.row=X, layout.pos.col=X))
grid.draw(g_panelB)
upViewport()


