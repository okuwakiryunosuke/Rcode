library(ggplot2)
library(grid)

args <- commandArgs(trailingOnly = TRUE)
run <- "C:/R/1214/02"
out <- "C:/AIM/AIMEnduse-master/output/2026-12-13"
dump <- "C:/GAMS/38/gdxdump.exe"
years <- seq(2020, 2050, 5)
bar_years <- c(2030, 2050)

read_gdx <- function(path, symbol, pattern = NULL) {
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv))
  status <- system2(dump, c(shQuote(normalizePath(path, mustWork = TRUE)),
                           paste0("symb=", symbol), "format=csv",
                           paste0("output=", shQuote(csv))))
  stopifnot(status == 0L)
  if (is.null(pattern)) return(read.csv(csv))
  con <- file(csv, "rt")
  on.exit(close(con), add = TRUE, after = FALSE)
  header <- readLines(con, 1)
  rows <- character()
  repeat {
    chunk <- readLines(con, 50000)
    if (!length(chunk)) break
    rows <- c(rows, grep(pattern, chunk, value = TRUE))
  }
  read.csv(text = c(header, rows), na.strings = c("EPS", "Eps", "NA"))
}

merged <- file.path(run, "main", "merged_output.gdx")
if (!file.exists(merged)) merged <- file.path(run, "merged_output.gdx")
e <- read_gdx(merged, "data_all",
              '^"Default","JPN","(Prm_Ene|Fin_Ene|Sec_Ene_Ele|Trd_Prm_Ene_|Trd_Sec_Ene_|Emi_CO2|Car_Seq_Geo_Sto_Bio)')
stopifnot(!anyDuplicated(e[c("Sv", "Sy")]))
lookup <- function(codes, year, required = TRUE) {
  rows <- e[e$Sy == year, ]
  values <- rows$Val[match(codes, rows$Sv)]
  if (required) stopifnot(all(is.finite(values)))
  replace(values, is.na(values), 0)
}

primary_codes <- c(Oil = "Oil", Coal = "Coa", "Natural gas" = "Gas",
                   Bioenergy = "Bio", Nuclear = "Nuc", Hydro = "Hyp",
                   Solar = "Solar", Wind = "Win", Geothermal = "Geo",
                   "Other renewables" = "Oth")
primary_colors <- c(Oil = "sandybrown", Coal = "grey50", "Natural gas" = "lightgoldenrod",
                    Bioenergy = "darkolivegreen2", Nuclear = "moccasin",
                    Hydro = "lightsteelblue", Solar = "lightsalmon", Wind = "lightskyblue3",
                    Geothermal = "peru", "Other renewables" = "#A8A8A8",
                    "Net liquid biofuel imports" = "#6E9C6D", "Net ammonia imports" = "#7499BC",
                    "Net synthetic fuel imports" = "#A26EAF", Other = "grey78")
net_codes <- c("Net liquid biofuel imports" = "Trd_Sec_Ene_Liq_Bio_Vol",
               "Net ammonia imports" = "Trd_Sec_Ene_Amm_Vol",
               "Net synthetic fuel imports" = "Trd_Sec_Ene_Syn_Vol")
primary <- do.call(rbind, lapply(years, function(y) {
  total <- lookup("Prm_Ene", y)
  values <- c(setNames(lookup(paste0("Prm_Ene_", primary_codes), y, FALSE), names(primary_codes)),
              setNames(-lookup(net_codes, y, FALSE), names(net_codes)))
  values <- c(values, Other = total - sum(values))
  data.frame(year = y, fuel = names(values), value = unname(values))
}))
primary <- subset(primary, fuel %in% names(which(tapply(abs(value), fuel, max) > 1e-7)))
primary$fuel <- factor(primary$fuel, names(primary_colors))

# The IAMC trade indicators use received imports and dispatched exports,
# matching the model self-sufficiency accounting for these Default years.
trade_types <- c("Prm_Ene_%s_Coa_Vol", "Prm_Ene_%s_Gas_Vol", "Prm_Ene_%s_Oil_Vol",
                 "Prm_Ene_%s_Bio_Vol", "Sec_Ene_%s_Liq_Oil_Vol",
                 "Sec_Ene_%s_Liq_Bio_Vol", "Sec_Ene_%s_Hyd_Vol",
                 "Sec_Ene_%s_Amm_Vol", "Sec_Ene_%s_Syn_Vol")
sufficiency <- do.call(rbind, lapply(years, function(y) {
  imports <- sum(lookup(paste0("Trd_", sprintf(trade_types, "Imp")), y, FALSE))
  exports <- sum(lookup(paste0("Trd_", sprintf(trade_types, "Exp")), y, FALSE))
  supply <- lookup("Prm_Ene", y) + lookup("Trd_Sec_Ene_Imp_Hyd_Vol", y, FALSE) -
    lookup("Trd_Sec_Ene_Exp_Hyd_Vol", y, FALSE)
  data.frame(year = y, supply = supply, imports = imports, exports = exports,
             percent = 100 * (1 - (imports - exports) / supply))
}))
reference <- subset(read.csv("C:/R/1214/japan_export_policy_three_way/japan_self_sufficiency_main.csv"),
                    policy == "Default", select = c(year, percent))
check <- merge(sufficiency, reference, by = "year")
stopifnot(max(abs(check$percent.x - check$percent.y)) < 1e-6)
print(sufficiency)
write.csv(sufficiency, file.path(out, "japan_default_slide_self_sufficiency.csv"), row.names = FALSE)

trade_codes <- c(COLR1 = "Coal", CRUR1 = "Oil (net)", OILR1 = "Oil (net)",
                 NGSR1 = "Natural gas", NGSR2 = "Natural gas", CRNR1 = "Liquid biomass",
                 CRNR2 = "Solid biomass", MCHR1 = "MCH", NH3R1 = "Ammonia",
                 SYFR1 = "Synthetic liquids", SYMR1 = "Synthetic methane", SYMR2 = "Synthetic methane")
trade_colors <- setNames(c("grey55", "sandybrown", "moccasin", "#A9D65D",
                           "darkolivegreen2", "thistle2", "#7499BC", "orchid", "orchid1"),
                         unique(trade_codes))
trade_path <- file.path(run, "gams_output", "gdx_merged", "trade_merged.gdx")
if (!file.exists(trade_path)) trade_path <- file.path(run, "trade_merged.gdx")
t <- read_gdx(trade_path, "trade_merged")
t <- subset(t, Sc == "Default" & Y5 %in% bar_years & xor(Sr == "JPN", Sr_1 == "JPN"))
stopifnot(all(bar_years %in% t$Y5), all(t$K_EXP %in% names(trade_codes)), all(is.finite(t$Val)))
trade <- aggregate(value ~ year + fuel + direction, data.frame(
  year = t$Y5, fuel = unname(trade_codes[t$K_EXP]),
  direction = ifelse(t$K_EXP %in% c("CRUR1", "OILR1"), "Net",
                     ifelse(t$Sr_1 == "JPN", "Imports", "Exports")),
  value = ifelse(t$Sr_1 == "JPN", t$Val, -t$Val)), sum)
trade$fuel <- factor(trade$fuel, names(trade_colors))

sector_codes <- list(Industry = "Fin_Ene_Ind", Buildings = c("Fin_Ene_Res", "Fin_Ene_Com"),
                     Transport = "Fin_Ene_Tra")
final_codes <- c(Oil = "Liq_Oil", Coal = "SolidsCoa", Gas = "Gas_Fos", Biomass = "SolidsBio",
                 Biofuel = "Liq_Bio", Solar = "Solar", Electricity = "Ele", Heat = "Heat",
                 Hydrogen = "Hyd", "Synthetic methane" = "Gas_Hyd_syn",
                 "Synthetic liquids" = "Liq_Hyd_syn")
final_colors <- c(Oil = "sandybrown", Coal = "grey70", Gas = "moccasin", Biomass = "#A9D65D",
                  Biofuel = "#DBFF70", Solar = "lightsalmon", Electricity = "lightsteelblue",
                  Heat = "salmon", Hydrogen = "thistle2", "Synthetic methane" = "orchid1",
                  "Synthetic liquids" = "orchid", Other = "grey78")
final <- do.call(rbind, lapply(bar_years, function(y) {
  do.call(rbind, lapply(names(sector_codes), function(sector) {
    codes <- sector_codes[[sector]]
    total <- sum(lookup(codes, y))
    values <- vapply(final_codes, function(fuel) sum(lookup(paste0(codes, "_", fuel), y, FALSE)), numeric(1))
    values <- c(values, Other = total - sum(values))
    stopifnot(abs(sum(values) - total) < 1e-10)
    data.frame(year = y, sector = sector, fuel = names(values), value = unname(values))
  }))
}))
final$sector <- factor(final$sector, names(sector_codes))
final <- subset(final, fuel %in% names(which(tapply(abs(value), fuel, max) > 1e-7)))
final$fuel <- factor(final$fuel, names(final_colors))

power_codes <- c(primary_codes[names(primary_codes) != "Other renewables"], Hydrogen = "Hyd_GT")
power_colors <- c(primary_colors[names(power_codes)[names(power_codes) != "Hydrogen"]],
                  Hydrogen = "thistle2", Other = "grey78")
power <- do.call(rbind, lapply(bar_years, function(y) {
  total <- lookup("Sec_Ene_Ele", y)
  values <- setNames(lookup(paste0("Sec_Ene_Ele_", power_codes), y, FALSE), names(power_codes))
  values <- c(values, Other = total - sum(values))
  data.frame(year = y, fuel = names(values), value = unname(values))
}))
power <- subset(power, fuel %in% names(which(tapply(abs(value), fuel, max) > 1e-5)))
power$fuel <- factor(power$fuel, names(power_colors))

style <- theme_bw(base_size = 12) + theme(
  plot.title = element_text(face = "bold"), plot.tag = element_text(face = "bold"),
  legend.position = "bottom", legend.text = element_text(size = 8), panel.grid.minor = element_blank(),
  panel.grid.major.x = element_blank(), legend.key.width = unit(0.45, "cm"))
years_axis <- scale_x_continuous(breaks = years)
bands <- do.call(rbind, lapply(c(1, -1), function(side) {
  top <- numeric(length(years))
  do.call(rbind, lapply(levels(droplevels(primary$fuel)), function(fuel) {
    part <- primary[primary$fuel == fuel, ]
    bottom <- top
    top <<- top + pmax(0, side * part$value[match(years, part$year)])
    data.frame(year = c(years, rev(years)), value = side * c(top, rev(bottom)),
               fuel = fuel, band = paste(fuel, side))
  }))
}))
a <- ggplot(bands, aes(year, value, fill = fuel, group = band)) +
  geom_polygon(colour = NA) + years_axis +
  scale_fill_manual(NULL, values = primary_colors, breaks = levels(droplevels(primary$fuel)),
    labels = function(x) sub("^Net (.*) imports$", "Net \\1", x)) +
  guides(fill = guide_legend(nrow = 3, byrow = TRUE)) +
  labs(title = "Primary energy supply", x = "Year", y = "EJ/year", tag = "a")
b <- ggplot(sufficiency, aes(year, percent)) +
  geom_line(colour = "#355D7A", linewidth = 0.85) + geom_point(colour = "#355D7A", size = 2) +
  years_axis + expand_limits(y = 0) +
  labs(title = "Energy self-sufficiency", x = "Year", y = "%", tag = "b")
emission_codes <- c("Energy supply" = "Emi_CO2_Ene_Sup", Industry = "Emi_CO2_Ene_Dem_Ind",
  Buildings = "Emi_CO2_Ene_Dem_Res_and_Com", Transport = "Emi_CO2_Ene_Dem_Tra",
  AFOFI = "Emi_CO2_Ene_Dem_AFO", "Industrial process" = "Emi_CO2_Ind_Pro",
  DACCS = "Emi_CO2_Oth", Other = "Emi_CO2_Ene_Dem_Oth_Sec")
emission_colors <- c("Energy supply" = "#D99C57", Industry = "#D97566", Buildings = "#82ACC3",
  Transport = "#8FB460", AFOFI = "#88C7BE", "Industrial process" = "#6C6C6C",
  DACCS = "#AF8CBD", BECCS = "#547942", Other = "#A1A1A1")
net <- data.frame(year = bar_years, value = vapply(bar_years, function(y)
  lookup("Emi_CO2_Ene_and_Ind_Pro_inc_Dir_Air_Cap", y, FALSE), numeric(1)))
emissions <- do.call(rbind, lapply(bar_years, function(y) {
  values <- setNames(lookup(emission_codes, y, FALSE), names(emission_codes))
  capture <- lookup("Car_Seq_Geo_Sto_Bio", y, FALSE)
  values["Energy supply"] <- values["Energy supply"] + capture
  values <- c(values, BECCS = -capture)
  values["Other"] <- values["Other"] + net$value[net$year == y] - sum(values)
  data.frame(year = y, sector = names(values), value = unname(values))
}))
emissions <- subset(emissions, sector %in% sector[abs(value) > .005])
emissions$sector <- factor(emissions$sector, names(emission_colors))
c_panel <- ggplot(emissions, aes(factor(year), value, fill = sector)) +
  geom_col(width = .55, position = position_stack(reverse = TRUE)) +
  geom_hline(yintercept = 0, linewidth = .3) +
  scale_fill_manual(NULL, values = emission_colors) +
  guides(fill = guide_legend(ncol = 2, byrow = TRUE)) +
  labs(title = "CO2 emissions by sector", x = "Year",
       y = expression("Mt CO"[2]*"/year"), tag = "c")
trade_panel <- ggplot(trade, aes(factor(year), value, fill = fuel)) +
  geom_col(width = 0.55, colour = "#575757", linewidth = 0.17) +
  geom_hline(yintercept = 0, linewidth = 0.3) + scale_fill_manual(NULL, values = trade_colors) +
  guides(fill = guide_legend(nrow = 3, byrow = TRUE)) +
  labs(title = "Fuel trade", subtitle = "Imports (+), exports (-); oil shown net", x = "Year", y = "EJ/year", tag = "d")
power_panel <- ggplot(power, aes(factor(year), value, fill = fuel)) +
  geom_col(position = position_stack(reverse = TRUE), width = 0.55) +
  scale_fill_manual(NULL, values = power_colors) +
  guides(fill = guide_legend(nrow = 3, byrow = TRUE)) +
  labs(title = "Secondary energy supply | Electricity",
       x = "Year", y = "EJ/year", tag = "e")
e_panel <- ggplot(final, aes(factor(year), value, fill = fuel)) +
  geom_col(position = position_stack(reverse = TRUE), width = 0.64) +
  facet_wrap(~sector, nrow = 1) +
  scale_fill_manual(NULL, values = final_colors) +
  guides(fill = guide_legend(nrow = 3, byrow = TRUE)) +
  labs(title = "Final energy by sector", x = "Year", y = "EJ/year", tag = "f")


slide_style <- style + theme(
  plot.title = element_text(size = 19, face = "bold"),
  plot.subtitle = element_text(size = 14),
  plot.tag = element_text(size = 16, face = "bold"),
  axis.text = element_text(size = 16, colour = "#303030"),
  axis.title = element_text(size = 16),
  strip.text = element_text(size = 14),
  legend.text = element_text(size = 13),
  legend.key.height = unit(.5, "cm"),
  plot.margin = margin(5, 9, 2, 5))
plots <- list(
  b + labs(tag = "a", subtitle = " ", y = "%") + scale_x_continuous(breaks = c(2020, 2030, 2040, 2050)),
  trade_panel + labs(tag = "b", subtitle = "Imports (+), exports (-); oil net") +
    guides(fill = guide_legend(ncol = 2, byrow = TRUE)),
  e_panel + labs(tag = "c", subtitle = " ") +
    guides(fill = guide_legend(ncol = 2, byrow = TRUE)))
draw <- function() {
  grid.newpage()
  pushViewport(viewport(layout = grid.layout(2, 3,
    widths = unit(c(1, 1.03, 1.44), "null"),
    heights = unit(c(5.2, 1.6), "null"))))
  for (i in seq_along(plots)) {
    panel_plot <- plots[[i]] + slide_style
    g <- ggplotGrob(panel_plot)
    legend <- g$grobs[[match("guide-box-bottom", g$layout$name)]]
    print(panel_plot + theme(legend.position = "none"),
          vp = viewport(layout.pos.row = 1, layout.pos.col = i))
    pushViewport(viewport(layout.pos.row = 2, layout.pos.col = i))
    grid.draw(legend)
    popViewport()
  }
  popViewport()
}
stem <- file.path(out, "japan_default_slide_three_panels")
cairo_pdf(paste0(stem, ".pdf"), width = 15, height = 7)
draw()
dev.off()
png(paste0(stem, ".png"), width = 15, height = 7, units = "in",
    res = 240, type = "cairo")
draw()
dev.off()
