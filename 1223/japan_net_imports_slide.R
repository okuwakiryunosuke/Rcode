source_file <- "C:/R/1223/03_japan_energy_comparison.R"
lines <- readLines(source_file, warn = FALSE)
eval(parse(text = head(lines, grep("^save_pair <-", lines)[1] - 1L)))
out <- "C:/AIM/AIMEnduse-master/output"
p <- trade_plot +
  facet_wrap(vars(fuel), nrow = 1, scales = "free_y") +
  labs(title = "Net imports by fuel", x = "Year", y = "EJ/year") +
  theme(plot.title = element_text(size = 13, face = "bold"),
        axis.text = element_text(size = 10),
        axis.title = element_text(size = 10),
        legend.text = element_text(size = 10),
        strip.text = element_text(size = 11, face = "bold"),
        plot.margin = margin(3, 6, 2, 6),
        panel.spacing = grid::unit(8, "pt"),
        legend.margin = margin(0, 0, 0, 0))
stem <- file.path(out, "japan_net_imports_slide_2005-2020")
ggsave(paste0(stem, ".png"), p, width = 12.5, height = 3.4, dpi = 240, bg = "white")
ggsave(paste0(stem, ".pdf"), p, width = 12.5, height = 3.4, device = cairo_pdf)
