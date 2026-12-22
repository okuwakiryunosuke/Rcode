library(ggplot2)
out <- "C:/AIM/AIMEnduse-master/output/1215"
cost <- read.csv(file.path(out, "cumulative_cost_comparison.csv"))
targets <- c("Default", paste0(seq(60, 100, 10), "%"))
cases <- c("ExpOn", "Nuclear off", "CCS 100 Mt", "Demand +20% outside Japan")
cost$target <- factor(sub("^SelfSuff", "", sub("([0-9]+)$", "\\1%", cost$scenario)), targets)
cost$case <- factor(cost$case, cases)
stopifnot(nrow(cost) == 24, !anyNA(cost$target), !anyNA(cost$case))
palette <- setNames(c("#565656", "#236AA5", "#A35716", "#497C54"), cases)
p <- ggplot(cost, aes(target, value, fill = case)) +
  geom_col(position = position_dodge(width = .82, preserve = "single"), width = .78) +
  scale_fill_manual(NULL, values = palette, breaks = cases,
                    labels = c("ExpOn", "NucleaOff", "CCSLow", "DemandHigh")) +
  scale_y_continuous(expand = expansion(mult = c(0, .06))) +
  labs(title = "Cumulative additional energy system cost",
       subtitle = "2021-2050 vs. Ref | 5% discount rate",
       x = "Self-sufficiency target", y = "Billion 2010 USD") +
  theme_bw(base_size = 18) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(), plot.title = element_text(face = "bold", size = 21),
        plot.subtitle = element_text(size = 16), axis.text = element_text(size = 17, colour = "#303030"),
        axis.title = element_text(size = 18), legend.text = element_text(size = 15),
        plot.margin = margin(8, 12, 5, 8)) +
  guides(fill = guide_legend(nrow = 1))
stem <- file.path(out, "japan_sensitivity_cost_slide")
ggsave(paste0(stem, ".png"), p, width = 12, height = 6, dpi = 240, bg = "white")
ggsave(paste0(stem, ".pdf"), p, width = 12, height = 6, device = cairo_pdf)
