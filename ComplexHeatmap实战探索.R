


library(ComplexHeatmap)
set.seed(123)
mat = matrix(rnorm(500), ncol = 10)
colnames(mat) = letters[1:10]
densityHeatmap(mat)

frequencyHeatmap(mat)

frequencyHeatmap(mat, use_3d = TRUE)

str(mat)
head(mat)


bar3D(x = 0.5, y = 0.5, w = 0.2, h = 0.2, l = unit(1, "cm"), theta = 60)
bar3D(x = seq(0.2, 0.8, length = 4), y = 0.5, w = unit(5, "mm"), h = unit(5, "mm"), 
      l = unit(1, "cm"), fill = c("red", "green", "blue", "purple"))


set.seed(7)
mat = matrix(runif(100), 10)
rownames(mat) = LETTERS[1:10]
colnames(mat) = letters[1:10]
Heatmap3D(mat, name = "mat", column_title = "This is a 3D heatmap")


mat = readRDS(system.file("extdata", "measles.rds", package = "ComplexHeatmap"))
year_text = as.numeric(colnames(mat))
year_text[year_text %% 10 != 0] = ""
ha_column = HeatmapAnnotation(
  year = anno_text(year_text, rot = 0, location = unit(1, "npc"), just = "top")
)
col_fun = circlize::colorRamp2(c(0, 800, 1000, 127000), c("white", "cornflowerblue", "yellow", "red"))
ht_opt$TITLE_PADDING = unit(c(15, 2), "mm")
Heatmap3D(mat, name = "cases", col = col_fun,
          cluster_columns = FALSE, show_row_dend = FALSE, 
          show_column_names = FALSE,
          row_names_side = "left", row_names_gp = gpar(fontsize = 8),
          column_title = 'Measles cases in US states 1930-2001\nVaccine introduced 1961',
          bottom_annotation = ha_column,
          heatmap_legend_param = list(at = c(0, 5e4, 1e5, 1.5e5), 
                                      labels = c("0", "50k", "100k", "150k")),
          # new arguments for Heatmap3D()
          bar_rel_width = 1, bar_rel_height = 1, bar_max_length = unit(2, "cm")
)
