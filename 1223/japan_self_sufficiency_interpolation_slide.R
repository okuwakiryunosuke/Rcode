library(ggplot2)

out <- "C:/AIM/AIMEnduse-master/output"
base <- 21.3531027901393
targets <- c(60, 70, 80, 90, 100)
d <- expand.grid(year = 2030:2050, goal = targets)
d$limit <- base + (d$goal - base) * (d$year - 2030) / 20
ends <- subset(d, year == 2050)
stopifnot(all(ends$limit == ends$goal))
pal <- c("60"="#0072B2", "70"="#009E73", "80"="#A15D00", "90"="#D55E00", "100"="#88419D")

p <- ggplot(d, aes(year, limit, group = goal, colour = factor(goal))) +
  geom_line(linewidth = 1.35) +
  geom_point(data = ends, size = 2.7) +
  geom_text(data = ends, aes(label = paste0(goal, "%")), hjust = 0,
            nudge_x = 0.35, size = 5.6, fontface = "bold") +
  annotate("point", x = 2030, y = base, size = 3.1, colour = "#222222") +
  annotate("text", x = 2030.25, y = 13, label = "2030 Default: 21.35%",
           hjust = 0, size = 5.6, colour = "#222222") +
  scale_colour_manual(values = pal, guide = "none") +
  scale_x_continuous(breaks = seq(2030, 2050, 5), limits = c(2029.4, 2053.8),
                     expand = expansion(mult = 0)) +
  scale_y_continuous(breaks = seq(0, 100, 20), limits = c(0, 105),
                     expand = expansion(mult = 0)) +
  labs(x = "Year", y = "Self-sufficiency lower bound (%)") +
  theme_classic(base_size = 19) +
  theme(panel.grid.major.y = element_line(colour = "#e5e5e5", linewidth = 0.32),
        axis.title = element_text(size = 18), axis.text = element_text(size = 17, colour = "#222222"), plot.margin = margin(3, 8, 2, 4))
ggsave(file.path(out, "japan_self_sufficiency_interpolation_slide.pdf"), p,
       width = 155, height = 125, units = "mm", device = cairo_pdf)
ggsave(file.path(out, "japan_self_sufficiency_interpolation_slide.png"), p,
       width = 155, height = 125, units = "mm", dpi = 600, bg = "white")
