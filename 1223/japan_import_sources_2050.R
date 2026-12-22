library(ggplot2)

root <- "C:/R/1214"
out <- file.path(root, "japan_export_policy_three_way")
policies <- c("Default", "All exports off", "Fossil exports off")
targets <- paste0(seq(60, 100, 10), "%")
regions <- c(USA = "United States", IDN = "Indonesia", BRA = "Brazil",
             XAF = "Sub-Saharan Africa", XOC = "Other Oceania")
fuels <- c(COLR1 = "Coal", CRUR1 = "Crude oil", OILR1 = "Oil products", NGSR1 = "Natural gas",
           NGSR2 = "Natural gas", CRNR1 = "Liquid biofuel", CRNR2 = "Solid biomass",
           MCHR1 = "MCH", NH3R1 = "Ammonia", SYFR1 = "Synthetic liquids",
           SYMR1 = "Synthetic methane", SYMR2 = "Synthetic methane")
read_trade <- function(folder, policy, include_exports = FALSE, years = 2050) {
  tmp <- tempfile(fileext = ".csv")
  on.exit(unlink(tmp))
  file <- file.path(root, folder, "trade_merged.gdx")
  status <- system2("C:/GAMS/38/gdxdump.exe",
                    c(shQuote(file), "symb=trade_merged", "format=csv", paste0("output=", shQuote(tmp))))
  stopifnot(status == 0L)
  x <- read.csv(tmp)
  inbound <- x$Sr_1 == "JPN" & x$Sr != "JPN"
  outbound <- x$Sr == "JPN" & x$Sr_1 != "JPN"
  x <- subset(x, Y5 %in% years & (inbound | (include_exports & outbound)) &
                (grepl("^SelfSuff", Sc) | (folder == "02" & Sc == "Default")) & Val > 0)
  x$policy <- ifelse(x$Sc == "Default", "Default", policy)
  x$direction <- ifelse(x$Sr_1 == "JPN", "Import", "Export")
  x$partner <- ifelse(x$direction == "Import", x$Sr, x$Sr_1)
  x$fuel <- unname(fuels[x$K_EXP])
  stopifnot(!anyNA(x$fuel))
  x
}
trade <- do.call(rbind, Map(read_trade, c("03", "04", "01", "02"), policies[c(2, 2, 3, 3)]))
groups <- split(trade, list(trade$policy, trade$Sc), drop = TRUE)
top <- do.call(rbind, lapply(groups, function(x) {
  by_fuel <- aggregate(Val ~ Sr + fuel, x, sum)
  totals <- aggregate(Val ~ Sr, by_fuel, sum)
  totals <- head(totals[order(-totals$Val, totals$Sr), ], 3)
  stopifnot(all(totals$Sr %in% names(regions)))
  details <- vapply(seq_len(nrow(totals)), function(i) {
    products <- by_fuel[by_fuel$Sr == totals$Sr[i], ]
    products <- products[order(-products$Val), ]
    major <- seq_len(nrow(products)) == 1 | products$Val / totals$Val[i] >= .35
    paste(products$fuel[major], collapse = " + ")
  }, character(1))
  data.frame(policy = x$policy[1], case = sub("^SelfSuff([0-9]+)$", "\\1%", x$Sc[1]),
             rank = seq_len(nrow(totals)), source = unname(regions[totals$Sr]), product = details)
}))
layout <- rbind(data.frame(policy = "Default", case = "Default", y = 14),
                data.frame(policy = policies[2], case = targets, y = 12:8),
                data.frame(policy = policies[3], case = targets, y = 6:2))
stopifnot(nrow(unique(top[c("policy", "case")])) == 10L)
cells <- merge(layout, top, all.x = TRUE)
cells$x <- c(2.30, 4.07, 5.84)[cells$rank]
no_import <- subset(cells, is.na(rank))
stopifnot(nrow(no_import) == 1L, no_import$policy == policies[2], no_import$case == "100%")
headings <- data.frame(x = c(.13, 2.30, 4.07, 5.84), label = c("Scenario", "1st supplier", "2nd supplier", "3rd supplier"))
sections <- data.frame(policy = policies[2:3], y = c(13, 7))
shown <- subset(cells, !is.na(rank))
p <- ggplot() +
  geom_rect(data = layout, aes(xmin = 0, xmax = 7.6, ymin = y - .48, ymax = y + .48),
            fill = "#F5F6F7") +
  geom_text(data = headings, aes(x, 15, label = label), hjust = 0, fontface = "bold", size = 3.6) +
  geom_text(data = sections, aes(.13, y, label = policy, colour = policy),
            hjust = 0, fontface = "bold", size = 3.7) +
  geom_text(data = layout, aes(.13, y, label = case), hjust = 0, size = 3.6) +
  geom_text(data = shown, aes(x, y + .17, label = source), hjust = 0, fontface = "bold", size = 3.5) +
  geom_text(data = shown, aes(x, y - .18, label = product), hjust = 0, size = 3.15, colour = "#444444") +
  geom_text(data = no_import, aes(2.30, y), label = "No imports", hjust = 0, size = 3.4) +
  scale_colour_manual(values = setNames(c("#1764AA", "#C45200"), policies[2:3]), guide = "none") +
  coord_cartesian(xlim = c(0, 7.6), ylim = c(1.4, 15.5), expand = FALSE) +
  labs(title = "Japan in 2050 | Leading fuel suppliers",
       subtitle = "Suppliers ranked by import volume; main fuels listed below each region.") +
  theme_void(base_size = 11) +
  theme(plot.title = element_text(face = "bold", size = 16, margin = margin(b = 4)),
        plot.subtitle = element_text(size = 10, margin = margin(b = 12)),
        plot.margin = margin(16, 14, 12, 14))
ggsave(file.path(out, "japan_import_sources_2050.pdf"), p, width = 11, height = 7.5, device = cairo_pdf)
ggsave(file.path(out, "japan_import_sources_2050.png"), p, width = 11, height = 7.5, dpi = 240, bg = "white")
