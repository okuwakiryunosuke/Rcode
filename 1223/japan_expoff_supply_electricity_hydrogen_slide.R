library(ggplot2)
library(grid)
out <- "C:/AIM/AIMEnduse-master/output/1215"
input <- "C:/R/1214/japan_export_policy_three_way"
targets <- c("Default", paste0(seq(60, 100, 10), "%"))
data <- subset(read.csv(file.path(input, "indicators_5year.csv")),
               export_policy == "All exports off" & Sy >= 2030)
primary <- subset(data, Sv == "Prm_Ene", c(target, Sy, Val))
names(primary) <- c("target", "year", "value")
default_primary <- subset(read.csv(file.path(out, "japan_sensitivity_primary_energy.csv")),
                          case == "ExpOn" & target == "Default")
primary <- rbind(primary, unique(data.frame(target = "Default",
                    year = default_primary$year, value = default_primary$total)))
fuels <- c(Oil = "Oil", Coal = "Coa", "Natural gas" = "Gas", Bioenergy = "Bio",
           Nuclear = "Nuc", Hydro = "Hyp", Solar = "Solar", Wind = "Win",
           Geothermal = "Geo", Hydrogen = "Hyd_GT")
palette <- c(Oil = "#F0A45F", Coal = "#858585", "Natural gas" = "#E9D47C",
             Bioenergy = "#ADD86D", Nuclear = "#F7DDA8", Hydro = "#A6BAD5",
             Solar = "#F69C85", Wind = "#89B3C7", Geothermal = "#C48846",
             Hydrogen = "#D6B4DB", Other = "#B9B9B9")
power <- do.call(rbind, lapply(split(data, list(data$target, data$Sy), drop = TRUE), function(d) {
  if (!d$Sy[1] %in% c(2040, 2050)) return(NULL)
  total <- d$Val[match("Sec_Ene_Ele", d$Sv)]
  parts <- d$Val[match(paste0("Sec_Ene_Ele_", fuels), d$Sv)]
  parts[is.na(parts)] <- 0
  stopifnot(is.finite(total), total - sum(parts) >= -1e-6)
  data.frame(target = d$target[1], year = d$Sy[1], fuel = c(names(fuels), "Other"),
             value = c(parts, max(0, total - sum(parts))))
}))
default_power <- subset(read.csv(file.path(out, "japan_sensitivity_electricity.csv")),
                        case == "ExpOn" & target == "Default" & year %in% c(2040, 2050))
power <- rbind(power, default_power[names(power)])
power <- subset(power, fuel %in% fuel[abs(value) > 1e-7])
hydrogen <- subset(read.csv(file.path(input, "japan_hydrogen_production.csv")),
                   year == 2050 & policy %in% c("Default", "All off"))
hydrogen$source[hydrogen$source == "Electricity"] <- "Electrolysis"
hydrogen <- subset(hydrogen, source %in% source[value > 1e-7])
stopifnot(nrow(primary) == 30, nrow(unique(power[c("target", "year")])) == 12,
          setequal(hydrogen$target, targets))
primary$target <- factor(primary$target, targets)
power$target <- factor(power$target, targets)
power$fuel <- factor(power$fuel, names(palette))
hydrogen$target <- factor(hydrogen$target, targets)
target_colors <- c(Default = "#555555", "60%" = "#0072B2", "70%" = "#009E73",
                   "80%" = "#A15D00", "90%" = "#D55E00", "100%" = "#88419D")
style <- theme_bw(base_size = 14) + theme(
  legend.position = "bottom", panel.grid.minor = element_blank(),
  plot.title = element_text(face = "bold", size = 17),
  axis.title = element_text(size = 14), axis.text = element_text(size = 13, colour = "#303030"),
  legend.text = element_text(size = 11), strip.text = element_text(size = 13),
  plot.tag = element_text(face = "bold", size = 16),
  plot.margin = margin(6, 9, 4, 6))
a <- ggplot(primary, aes(year, value, colour = target)) +
  geom_line(linewidth = .85) + geom_point(size = 2) +
  scale_colour_manual(NULL, values = target_colors) +
  scale_x_continuous(breaks = c(2030, 2040, 2050)) +
  guides(colour = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Total primary energy supply", x = "Year", y = "EJ/year", tag = "a") + style
b <- ggplot(power, aes(target, value, fill = fuel)) +
  geom_col(width = .72, position = position_stack(reverse = TRUE)) +
  facet_grid(~year) +
  scale_fill_manual(NULL, values = palette) +
  guides(fill = guide_legend(nrow = 3, byrow = TRUE)) +
  labs(title = "Electricity generation mix", x = NULL, y = "EJ/year", tag = "b") +
  style + theme(axis.text.x = element_text(angle = 45, hjust = 1, size = 12))
c <- ggplot(hydrogen, aes(target, value, fill = source)) +
  geom_col(width = .70) +
  scale_fill_manual(NULL, values = c(Electrolysis = "#A6BAD5", Bioenergy = "#ADD86D",
      "Natural gas" = "#E9D47C", Coal = "#858585", Oil = "#F0A45F", Other = "#B9B9B9",
      Nuclear = "#F7DDA8", Solar = "#F69C85")) +
  labs(title = "Hydrogen production, 2050", x = NULL, y = "EJ/year", tag = "c") +
  style + theme(axis.text.x = element_text(angle = 45, hjust = 1))
plots <- list(a, b, c)
draw <- function() {
  grid.newpage()
  pushViewport(viewport(layout = grid.layout(2, 3,
    widths = unit(c(1.05, 1.4, 1), "null"), heights = unit(c(4.6, 1.5), "null"))))
  for (i in seq_along(plots)) {
    g <- ggplotGrob(plots[[i]])
    legend <- g$grobs[[match("guide-box-bottom", g$layout$name)]]
    print(plots[[i]] + theme(legend.position = "none"), vp = viewport(layout.pos.row = 1, layout.pos.col = i))
    pushViewport(viewport(layout.pos.row = 2, layout.pos.col = i))
    grid.draw(legend)
    popViewport()
  }
  popViewport()
}
stem <- file.path(out, "japan_expoff_supply_electricity_hydrogen_slide")
cairo_pdf(paste0(stem, ".pdf"), width = 16, height = 6.5)
draw()
dev.off()
png(paste0(stem, ".png"), width = 16, height = 6.5, units = "in", res = 240, type = "cairo")
draw()
dev.off()
