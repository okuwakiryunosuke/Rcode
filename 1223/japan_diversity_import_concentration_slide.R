library(ggplot2)
library(grid)

out <- "C:/R/1214/japan_export_policy_three_way"
policies <- c("Default", "All exports off", "Fossil exports off")
targets <- c("Default", paste0(seq(60, 100, 10), "%"))
colors <- setNames(c("#555555", "#1764AA", "#C45200"), policies)
shapes <- setNames(c(18, 16, 17), policies)
line_types <- setNames(c("solid", "solid", "dashed"), policies)

read_results <- function(name) {
  x <- read.csv(file.path(out, name))
  x <- subset(x, export_policy %in% policies)
  x$export_policy <- factor(x$export_policy, policies)
  x$target <- factor(x$target, targets)
  x
}
index <- read_results("japan_primary_shannon.csv")
trade <- read_results("japan_import_top3_2050.csv")
stopifnot(nrow(index) == 77L, nrow(trade) == 11L, sum(trade$imports_EJ > 0) == 10L)

style <- theme_bw(base_size = 17) + theme(
  plot.title = element_text(face = "bold", size = 19), axis.text = element_text(size = 15), axis.title = element_text(size = 16), legend.text = element_text(size = 15), panel.grid.minor = element_blank(),
  strip.background = element_rect(fill = "#EDF0F1"), strip.text = element_text(face = "bold"),
  legend.position = "bottom", plot.margin = margin(8, 12, 4, 12))
p <- ggplot(index, aes(year, shannon, colour = export_policy, shape = export_policy,
                        linetype = export_policy)) +
  geom_line(linewidth = 1) + geom_point(size = 2.6) +
  facet_grid(~target) +
  scale_x_continuous(breaks = c(2020, 2035, 2050), expand = expansion(add = 3)) +
  scale_colour_manual(NULL, values = colors, breaks = policies, labels = c("Default", "ExpOff", "ExpOn")) + scale_shape_manual(NULL, values = shapes, breaks = policies, labels = c("Default", "ExpOff", "ExpOn")) +
  scale_linetype_manual(NULL, values = line_types, breaks = policies, labels = c("Default", "ExpOff", "ExpOn")) + expand_limits(y = 0) +
  labs(title = "a) Primary energy supply diversity", x = "Year", y = "Shannon index") +
  style + theme(panel.spacing.x = unit(6, "pt"))

q <- ggplot(subset(trade, imports_EJ > 0),
            aes(imports_EJ, top3_share_pct, colour = export_policy)) +
  geom_point(aes(shape = export_policy), size = 4) +
  geom_text(aes(label = target), nudge_y = 1.8, size = 5, show.legend = FALSE) +
  scale_colour_manual(NULL, values = colors, breaks = policies, labels = c("Default", "ExpOff", "ExpOn")) + scale_shape_manual(NULL, values = shapes, breaks = policies, labels = c("Default", "ExpOff", "ExpOn")) +
  scale_x_continuous(expand = expansion(mult = c(.06, .10))) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), expand = expansion(mult = c(.06, .14))) +
  labs(title = "b) Fuel imports and supplier concentration in 2050",
       x = "Gross fuel imports (EJ/year)", y = "Share of top three supplying regions") + style


legend_plot <- ggplotGrob(p)
legend <- legend_plot$grobs[[match("guide-box-bottom", legend_plot$layout$name)]]
draw <- function() {
  grid.newpage()
  pushViewport(viewport(layout = grid.layout(3, 1, heights = unit(c(3.6, 4.1, .55), "null"))))
  print(p + theme(legend.position = "none"), vp = viewport(layout.pos.row = 1))
  print(q + theme(legend.position = "none") +
    labs(subtitle = "ExpOff_100: no imports"), vp = viewport(layout.pos.row = 2))
  pushViewport(viewport(layout.pos.row = 3))
  grid.draw(legend)
  popViewport(2)
}
stem <- "C:/AIM/AIMEnduse-master/output/1215/japan_diversity_import_concentration_slide"
cairo_pdf(paste0(stem, ".pdf"), width = 13, height = 9)
draw()
dev.off()
png(paste0(stem, ".png"), width = 13, height = 9, units = "in", res = 240, type = "cairo")
draw()
dev.off()
