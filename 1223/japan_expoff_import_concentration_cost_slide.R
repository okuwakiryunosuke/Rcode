library(ggplot2)
library(grid)
input <- "C:/R/1214/japan_export_policy_three_way"
out <- "C:/AIM/AIMEnduse-master/output/1215"
targets <- c("Default", paste0(seq(60, 100, 10), "%"))
trade <- subset(read.csv(file.path(input, "japan_import_top3_2050.csv")),
                export_policy %in% c("Default", "All exports off"))
cost <- subset(read.csv(file.path(input, "japan_discounted_cost_by_period.csv")),
               policy %in% c("Default", "All exports off"))
stopifnot(nrow(trade) == 6, nrow(cost) == 18,
          trade$imports_EJ[trade$target == "100%"] == 0)
trade$target <- factor(trade$target, targets)
cost$target <- factor(cost$target, targets)
periods <- c("2021-2030", "2031-2040", "2041-2050")
cost$period <- factor(cost$period, periods)
policy_colors <- c(Default = "#555555", "All exports off" = "#1764AA")
period_colors <- c("2021-2030" = "#AAC8DF", "2031-2040" = "#679CC3", "2041-2050" = "#1764AA")
style <- theme_bw(base_size = 17) + theme(
  plot.title = element_text(face = "bold", size = 19), plot.tag = element_text(face = "bold", size = 17),
  plot.subtitle = element_text(size = 14),
  axis.title = element_text(size = 17), axis.text = element_text(size = 16, colour = "#303030"),
  legend.text = element_text(size = 14), legend.position = "bottom",
  panel.grid.minor = element_blank(), plot.margin = margin(8, 14, 5, 8))
a <- ggplot(subset(trade, imports_EJ > 0),
            aes(imports_EJ, top3_share_pct, colour = export_policy)) +
  geom_point(aes(shape = export_policy), size = 4) +
  geom_text(aes(label = target), nudge_y = 2.2, size = 5.4, show.legend = FALSE) +
  scale_colour_manual(NULL, values = policy_colors, labels = c("Default", "ExpOff")) +
  scale_shape_manual(NULL, values = c(Default = 18, "All exports off" = 16),
                     labels = c("Default", "ExpOff")) +
  scale_x_continuous(breaks = seq(0, 8, 2), limits = c(0, 8)) +
  scale_y_continuous(labels = function(x) paste0(x, "%"), breaks = seq(50, 100, 10),
                     limits = c(50, 108)) +
  labs(title = "Fuel imports and supplier concentration",
       subtitle = "2050 | ExpOff_100: no imports",
       x = "Gross fuel imports (EJ/year)", y = "Share of top three supplier regions", tag = "a") + style
cost$fill_key <- paste(cost$policy, cost$period, sep = "|")
cost$fill_key <- factor(cost$fill_key, levels = as.vector(outer(c("Default", "All exports off"), periods, paste, sep = "|")))
colors <- c(setNames(c("#BDBDBD", "#929292", "#555555"), paste("Default", periods, sep = "|")),
            setNames(period_colors, paste("All exports off", periods, sep = "|")))
b <- ggplot(cost, aes(target, discounted, fill = fill_key, group = period)) +
  geom_col(width = .7, position = position_stack(reverse = TRUE)) +
  scale_fill_manual(NULL, values = colors, breaks = paste("All exports off", periods, sep = "|"),
                    labels = periods) +
  labs(title = "Cumulative additional energy system cost",
       subtitle = "2021-2050 vs. Ref | 5% discount rate",
       x = "Self-sufficiency target", y = "Billion 2010 USD", tag = "b") +
  style + theme(panel.grid.major.x = element_blank(), axis.text.x = element_text(angle = 25, hjust = 1))
draw <- function() {
  grid.newpage()
  pushViewport(viewport(layout = grid.layout(1, 2, widths = unit(c(1, 1), "null"))))
  print(a, vp = viewport(layout.pos.col = 1))
  print(b, vp = viewport(layout.pos.col = 2))
  popViewport()
}
stem <- file.path(out, "japan_expoff_import_concentration_cost_slide")
cairo_pdf(paste0(stem, ".pdf"), width = 15, height = 6.8)
draw()
dev.off()
png(paste0(stem, ".png"), width = 15, height = 6.8, units = "in", res = 240, type = "cairo")
draw()
dev.off()
