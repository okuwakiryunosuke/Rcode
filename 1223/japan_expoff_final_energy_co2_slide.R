library(ggplot2)
library(grid)
out <- "C:/AIM/AIMEnduse-master/output/1215"
input <- "C:/R/1214/japan_export_policy_three_way"
targets <- c("2030", "Default", paste0(seq(60, 100, 10), "%"))
d <- subset(read.csv(file.path(input, "indicators_5year.csv")),
            export_policy == "All exports off" & Sy == 2050 & grepl("^Fin_Ene_", Sv))
default <- read.csv(file.path(out, "default_slide_final_energy_input.csv"), header = FALSE,
                    col.names = c("Sc", "Sr", "Sv", "Sy", "Val"))
default$target <- ifelse(default$Sy == 2030, "2030", "Default")
d <- rbind(d[c("Sc", "Sr", "Sv", "Sy", "Val", "target")], default)
sectors <- list(Industry = "Ind", Buildings = c("Res", "Com"), Transport = "Tra")
fuel_codes <- c(Oil = "Liq_Oil", Coal = "SolidsCoa", Gas = "Gas_Fos", Biomass = "SolidsBio",
                 Biofuel = "Liq_Bio", Solar = "Solar", Electricity = "Ele", Heat = "Heat",
                 Hydrogen = "Hyd", "Synthetic methane" = "Gas_Hyd_syn", "Synthetic liquids" = "Liq_Hyd_syn")
fuel_colors <- c(Oil = "#F0A45F", Coal = "#AFAFAF", Gas = "#FFE0A6", Biomass = "#A9D65D",
                 Biofuel = "#DBFF70", Solar = "#F69C85", Electricity = "#A6BAD5", Heat = "#D97566",
                 Hydrogen = "#D6B4DB", "Synthetic methane" = "#8951A0", "Synthetic liquids" = "#D578CE",
                 Other = "#B9B9B9")
final <- do.call(rbind, lapply(split(d, d$target), function(x) {
  stopifnot(!anyDuplicated(x$Sv))
  do.call(rbind, lapply(names(sectors), function(s) {
    ids <- paste0("Fin_Ene_", sectors[[s]])
    stopifnot(all(ids %in% x$Sv))
    total <- sum(x$Val[match(ids, x$Sv)])
    parts <- vapply(fuel_codes, function(code)
      sum(x$Val[match(paste0(ids, "_", code), x$Sv)], na.rm = TRUE), numeric(1))
    stopifnot(total - sum(parts) >= -1e-7)
    data.frame(target = x$target[1], sector = s, fuel = c(names(parts), "Other"),
               value = c(parts, max(0, total - sum(parts))))
  }))
}))
co2 <- subset(read.csv(file.path(input, "emissions_by_sector.csv")),
              export_policy == "All exports off" & year == 2050,
              select = c(target, fuel, value))
de <- subset(read.csv(file.path(out, "japan_sensitivity_emissions.csv")),
             case == "ExpOn" & target == "Default" & year %in% c(2030, 2050))
de$target <- ifelse(de$year == 2030, "2030", "Default")
co2 <- rbind(co2, data.frame(target = de$target, fuel = de$sector, value = de$value))
emission_colors <- c("Energy supply" = "#D99C57", Industry = "#D97566", Buildings = "#82ACC3",
                     Transport = "#8FB460", AFOFI = "#88C7BE", "Industrial process" = "#6C6C6C",
                     DACCS = "#AF8CBD", BECCS = "#547942", Other = "#A1A1A1")
stopifnot(nrow(unique(final[c("target", "sector")])) == 21, setequal(co2$target, targets))
final <- subset(final, fuel %in% fuel[abs(value) > 1e-7])
co2 <- subset(co2, fuel %in% fuel[abs(value) > .005] & fuel %in% names(emission_colors))
final$target <- factor(final$target, targets)
co2$target <- factor(co2$target, targets)
final$sector <- factor(final$sector, names(sectors))
final$fuel <- factor(final$fuel, names(fuel_colors))
co2$fuel <- factor(co2$fuel, names(emission_colors))
style <- theme_bw(base_size = 15) + theme(
  legend.position = "bottom", panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
  plot.title = element_text(face = "bold", size = 18), plot.tag = element_text(face = "bold", size = 17),
  axis.text = element_text(size = 14, colour = "#303030"),
  axis.text.x = element_text(angle = 40, hjust = 1, size = 13),
  axis.title = element_text(size = 16), strip.text = element_text(size = 15, face = "bold"),
  legend.text = element_text(size = 12), legend.key.width = unit(.45, "cm"),
  plot.margin = margin(6, 10, 3, 6))
a <- ggplot(final, aes(target, value, fill = fuel)) +
  geom_col(width = .73, position = position_stack(reverse = TRUE)) +
  facet_grid(~sector) +
  scale_fill_manual(NULL, values = fuel_colors) +
  guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
  labs(title = "Final energy consumption by sector", subtitle = "2030 baseline and 2050 scenarios",
       x = NULL, y = "EJ/year", tag = "a") + style
b <- ggplot(co2, aes(target, value, fill = fuel)) +
  geom_col(width = .72, position = position_stack(reverse = TRUE)) +
  geom_hline(yintercept = 0, colour = "grey45", linewidth = .35) +
  scale_fill_manual(NULL, values = emission_colors) +
  guides(fill = guide_legend(ncol = 2, byrow = TRUE)) +
  labs(title = "CO2 emissions by sector", subtitle = "2030 baseline and 2050 scenarios",
       x = NULL, y = expression("Mt CO"[2]*"/year"), tag = "b") + style
plots <- list(a, b)
draw <- function() {
  grid.newpage()
  pushViewport(viewport(layout = grid.layout(2, 2,
    widths = unit(c(1.8, 1), "null"), heights = unit(c(4.9, 1.7), "null"))))
  for (i in seq_along(plots)) {
    g <- ggplotGrob(plots[[i]])
    legend <- g$grobs[[match("guide-box-bottom", g$layout$name)]]
    print(plots[[i]] + theme(legend.position = "none"),
          vp = viewport(layout.pos.row = 1, layout.pos.col = i))
    pushViewport(viewport(layout.pos.row = 2, layout.pos.col = i))
    grid.draw(legend)
    popViewport()
  }
  popViewport()
}
stem <- file.path(out, "japan_expoff_final_energy_co2_slide")
cairo_pdf(paste0(stem, ".pdf"), width = 16, height = 7)
draw()
dev.off()
png(paste0(stem, ".png"), width = 16, height = 7, units = "in", res = 240, type = "cairo")
draw()
dev.off()
