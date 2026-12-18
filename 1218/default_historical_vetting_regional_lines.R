library(ggplot2)
out <- "C:/R/1218"
data <- read.csv("C:/AIM/AIMEnduse-master/output/1215/default_historical_vetting.csv")
metrics <- c("Primary total", "Coal", "Oil", "Natural gas", "Final total", "Industry", "Buildings", "Transport")
years <- c(2005, 2010, 2015, 2020)
regions <- c("World", sort(setdiff(unique(data$region), "World")))
data$region <- factor(data$region, levels = regions)
stopifnot(setequal(data$metric, metrics), setequal(data$year, years))
plots <- lapply(metrics, function(metric_name) {
  x <- data[data$metric == metric_name, ]
  ggplot(x, aes(year)) +
    geom_ribbon(aes(ymin = .90 * actual, ymax = 1.10 * actual, fill = "WBAL 90-110%"), alpha = .48) +
    geom_line(aes(y = actual, colour = "IEA WBAL"), linewidth = .55) +
    geom_point(aes(y = actual, colour = "IEA WBAL"), size = 1.15) +
    geom_line(aes(y = model, colour = "Default"), linewidth = .65) +
    geom_point(aes(y = model, colour = "Default"), size = 1.35) +
    facet_wrap(~region, ncol = 6, scales = "free_y") +
    scale_colour_manual(NULL, values = c(Default = "#385F85", "IEA WBAL" = "#687E73"),
                        breaks = c("Default", "IEA WBAL")) +
    scale_fill_manual(NULL, values = c("WBAL 90-110%" = "#B2C6BA")) +
    scale_x_continuous(breaks = years, labels = substr(years, 3, 4), minor_breaks = NULL) +
    labs(title = paste("Historical vetting |", metric_name), x = "Year (2005-2020)", y = "EJ/year") +
    theme_bw(base_size = 10) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank(),
          strip.background = element_rect(fill = "#EDF0F1"), strip.text = element_text(face = "bold"),
          plot.title = element_text(face = "bold"), panel.spacing = grid::unit(8, "pt"))
})
names_out <- c("primary_total", "coal", "oil", "natural_gas", "final_total", "industry", "buildings", "transport")
for (i in seq_along(plots)) {
  ggsave(file.path(out, paste0("default_vetting_", names_out[i], ".png")), plots[[i]],
         width = 15, height = 12, dpi = 150, bg = "white")
}