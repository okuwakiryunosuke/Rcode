source_lines <- readLines("C:/R/1223/japan_import_sources_2050.R", warn = FALSE)
eval(parse(text = head(source_lines, grep("^trade <-", source_lines)[1] - 1L)))

out <- "C:/AIM/AIMEnduse-master/output/1215"
dir.create(out, showWarnings = FALSE)
years <- seq(2035, 2050, 5)
trade <- do.call(rbind, Map(function(folder, policy)
  read_trade(folder, policy, include_exports = FALSE, years = years),
  c("03", "04", "01", "02"), policies[c(2, 2, 3, 3)]))
trade$fuel[trade$fuel %in% c("Crude oil", "Oil products")] <- "Oil"
by_fuel <- aggregate(Val ~ policy + Sc + partner + direction + fuel, subset(trade, Y5 == 2050), sum)
fuel_colors <- c(Coal = "grey55", Oil = "sandybrown",
                 "Natural gas" = "moccasin", "Solid biomass" = "darkolivegreen2",
                 "Liquid biofuel" = "#A9D65D", MCH = "thistle2", Ammonia = "#7499BC",
                 "Synthetic liquids" = "orchid", "Synthetic methane" = "orchid1")
positions <- data.frame(
  Sr = c("CAN", "USA", "MEX", "XLM", "BRA", "XOC", "AUS",
         "IDN", "MYS", "VNM", "XSA", "XAF", "CHN", "KOR", "XSE"),
  x = c(9.5, 9.75, 9.75, 9.75, 9.4, 7.65, 5.9, 3.95, 2.4, .75, .65, .65, 2.8, 4.45, .66),
  y = c(5.55, 4.65, 3.69, 2.72, 1.65, .48, .48, .48, .48, 1.45, 2.48, 3.66, 5.47, 5.6, .64),
  end_x = c(6.18, 6.08, 5.86, 5.78, 5.60, 5.40, 5.20, 5.00, 4.85, 4.70, 4.61, 4.68, 5.36, 5.58, 4.65),
  end_y = c(4.70, 4.19, 3.66, 3.44, 3.24, 2.86, 2.75, 2.78, 2.86, 2.96, 3.18, 3.54, 4.41, 4.57, 2.83))

# Simplified outlines for the five main island groups, drawn in schematic coordinates.
positions <- rbind(positions, data.frame(Sr = "XEA", x = 6.55, y = 5.62, end_x = 6.13, end_y = 4.96))
japan <- data.frame(
  island = rep(c("Hokkaido", "Honshu", "Shikoku", "Kyushu", "Okinawa"), c(8, 17, 5, 7, 4)),
  x = c(5.85, 6.00, 6.13, 6.48, 6.28, 6.08, 5.94, 5.76,
        5.75, 5.96, 5.96, 5.87, 5.82, 5.58, 5.43, 5.24, 4.99, 4.82, 4.97, 5.15,
        5.36, 5.49, 5.55, 5.59, 5.68,
        4.98, 5.17, 5.33, 5.21, 5.02,
        4.77, 4.96, 4.99, 4.93, 4.78, 4.64, 4.65,
        4.43, 4.56, 4.52, 4.40),
  y = c(4.59, 4.89, 5.24, 4.98, 4.73, 4.66, 4.50, 4.42,
        4.47, 4.40, 4.15, 3.97, 3.72, 3.48, 3.37, 3.40, 3.31, 3.32, 3.50, 3.53,
        3.63, 3.79, 4.04, 4.21, 4.35,
        3.18, 3.24, 3.23, 3.10, 3.08,
        3.24, 3.25, 3.09, 2.98, 2.82, 2.97, 3.15,
        2.66, 2.72, 2.61, 2.58)
)

selected <- subset(by_fuel, policy %in% c("Default", "All exports off"))
active_fuels <- names(fuel_colors)[names(fuel_colors) %in% selected$fuel]
stopifnot(all(selected$partner %in% positions$Sr))

# One arrow per supplier, with parallel coloured bands proportional to fuel volumes.
make_arrow <- function(source, total, products, direction, bidirectional) {
  pos <- positions[match(source, positions$Sr), ]
  origin <- c(pos$x, pos$y)
  tip <- c(pos$end_x, pos$end_y)
  outgoing <- direction == "Export"
  if (outgoing) {
    swap <- origin
    origin <- tip
    tip <- swap
  }
  delta <- tip - origin
  length <- sqrt(sum(delta^2))
  normal <- c(-delta[2], delta[1]) / length
  offset_lane <- if (bidirectional) .18 else 0
  point <- function(t, offset) origin + t * delta + (offset + offset_lane) * normal
  widths <- max(.04, .29 * total) * products$Val / total
  bounds <- c(0, cumsum(widths)) - sum(widths) / 2
  fractions <- (bounds - bounds[1]) / sum(widths)
  head_width <- max(.09, sum(widths) * 1.65)
  head_bounds <- head_width * (fractions - .5)
  start_head <- 1 - min(.35 / length + sum(widths) / (2 * length), .30)
  bands <- do.call(rbind, lapply(seq_len(nrow(products)), function(i) {
    coords <- rbind(point(0, bounds[i]), point(start_head, bounds[i]),
                    point(start_head, head_bounds[i]), point(1, 0),
                    point(start_head, head_bounds[i + 1L]), point(start_head, bounds[i + 1L]),
                    point(0, bounds[i + 1L]))
    data.frame(x = coords[, 1], y = coords[, 2], fuel = products$fuel[i],
               band = paste(direction, source, i), direction = direction)
  }))
  label_at <- point(if (bidirectional) { if (outgoing) .53 else .06 } else if (outgoing) .92 else .06, 0)
  list(bands = bands, label = data.frame(x = label_at[1], y = label_at[2],
       partner = source, direction = direction,
       label = sprintf("%s\n%.3g", source, total)))
}

make_plot <- function(policy, target, compact = FALSE) {
  code <- if (policy == "Default") "Default" else paste0("SelfSuff", sub("%", "", target))
  flows <- selected[selected$policy == policy & selected$Sc == code, ]
  p <- ggplot() +
    geom_polygon(data = japan, aes(x, y, group = island), fill = "#E1E9EB",
                 colour = "#425960", linewidth = .45) +
    coord_fixed(xlim = c(0, 10.35), ylim = c(0, 6.0), expand = FALSE) +
    labs(title = if (compact) NULL else if (policy == "Default") "Japan in 2050 | Default" else
           paste("Japan in 2050 |", target, "self-sufficiency target"),
         subtitle = if (compact) NULL else policy,
         caption = if (compact) NULL else "Labels show AIM region codes and EJ/year. Positions are schematic. Tiny flows use a minimum arrow width.") +
    theme_void(base_size = 12) +
    theme(plot.title = element_text(size = 17, face = "bold"),
          plot.subtitle = element_text(size = 12, margin = margin(t = 4, b = 6)),
          plot.caption = element_text(colour = "#505050", hjust = 0, margin = margin(t = 6)),
          legend.position = "bottom", legend.text = element_text(size = 10),
          plot.margin = margin(18, 18, 12, 18))
  if (!nrow(flows)) {
    return(p + annotate("text", x = 5.4, y = 1.46, label = "No imports", size = 6, colour = "#505050"))
  }
  suppliers <- aggregate(Val ~ partner + direction, flows, sum)
  arrows <- lapply(seq_len(nrow(suppliers)), function(i) {
    partner <- suppliers$partner[i]
    direction <- suppliers$direction[i]
    products <- flows[flows$partner == partner & flows$direction == direction, ]
    make_arrow(partner, suppliers$Val[i], products, direction, sum(suppliers$partner == partner) > 1L)
  })
  bands <- do.call(rbind, lapply(arrows, `[[`, "bands"))
  labels <- do.call(rbind, lapply(arrows, `[[`, "label"))
  labels$anchor_x <- labels$x
  labels$anchor_y <- labels$y
  if (policy == "Fossil exports off" && target == "100%") {
    offsets <- data.frame(partner = c("CHN", "KOR", "CAN", "MEX", "XOC", "XSE", "VNM"),
                          direction = c(rep("Export", 6), "Import"),
                          dx = c(-.12, .15, .08, .16, -.06, .10, -.12),
                          dy = c(.24, .32, .26, -.32, .24, -.38, .25))
    pos <- match(paste(labels$partner, labels$direction), paste(offsets$partner, offsets$direction))
    moved <- !is.na(pos)
    labels$x[moved] <- labels$x[moved] + offsets$dx[pos[moved]]
    labels$y[moved] <- labels$y[moved] + offsets$dy[pos[moved]]
  }
  if (compact) {
    # Reserve room for two-line labels at the overview's panel width.
    offsets <- expand.grid(dx = seq(-2.4, 2.4, .12), dy = seq(-1.8, 1.8, .12))
    offsets <- offsets[order(offsets$dx^2 + offsets$dy^2), ]
    for (i in seq_len(nrow(labels))) {
      cx <- labels$x[i] + offsets$dx
      cy <- labels$y[i] + offsets$dy
      clear <- cx >= .88 & cx <= 9.47 & cy >= .42 & cy <= 5.58
      if (i > 1L) {
        for (j in seq_len(i - 1L)) {
          clear <- clear & (abs(cx - labels$x[j]) >= 1.75 | abs(cy - labels$y[j]) >= .95)
        }
      }
      candidate <- which(clear)[1L]
      stopifnot(!is.na(candidate))
      labels$x[i] <- cx[candidate]
      labels$y[i] <- cy[candidate]
    }
  }
  leaders <- subset(labels, x != anchor_x | y != anchor_y)
  bands$fuel <- factor(bands$fuel, active_fuels)
  p + geom_polygon(data = subset(bands, direction == "Import"),
                   aes(x, y, group = band, fill = fuel), alpha = .58, show.legend = TRUE) +
    geom_polygon(data = subset(bands, direction == "Export"),
                 aes(x, y, group = band, fill = fuel), colour = "#777C83", linewidth = .22,
                 show.legend = FALSE) +
    geom_segment(data = leaders, aes(x = anchor_x, y = anchor_y, xend = x, yend = y),
                 colour = "#777C83", linewidth = .22) +
    geom_label(data = subset(labels, direction == "Import"),
               aes(x, y, label = label), size = if (compact) 4.8 else 4.0, fontface = "bold",
               label.padding = grid::unit(.10, "lines"), linewidth = .2, fill = "white") +
    geom_label(data = subset(labels, direction == "Export"),
               aes(x, y, label = label), size = if (compact) 4.8 else 4.0, fontface = "bold",
               label.padding = grid::unit(.10, "lines"), linewidth = .2,
               fill = "#767C83", colour = "white") +
    scale_fill_manual(NULL, values = fuel_colors, limits = active_fuels, drop = FALSE) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE))
}

jobs <- data.frame(target = c("Default", targets),
                   policy = c("Default", rep("All exports off", length(targets))))
jobs$label <- ifelse(jobs$policy == "Default", "Default",
                     paste0("ExpOff_", sub("%", "", jobs$target)))
plots <- Map(function(policy, target, name) {
  make_plot(policy, target, compact = TRUE) +
    labs(title = name) +
    theme(legend.position = "none", plot.title = element_text(size = 19, face = "bold", hjust = .5),
          plot.margin = margin(2, 4, 2, 4))
}, jobs$policy, jobs$target, jobs$label)
legend_plot <- ggplotGrob(make_plot("Default", "Default") +
  guides(fill = guide_legend(nrow = 1, byrow = TRUE)) +
  theme(legend.text = element_text(size = 15), legend.key.size = grid::unit(.55, "cm")))
legend <- legend_plot$grobs[[match("guide-box-bottom", legend_plot$layout$name)]]
draw <- function() {
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(3, 3,
    heights = grid::unit(c(3.4, 3.4, .5), "null"))))
  for (i in seq_along(plots))
    print(plots[[i]], vp = grid::viewport(layout.pos.row = (i - 1L) %/% 3L + 1L,
                                          layout.pos.col = (i - 1L) %% 3L + 1L))
  grid::pushViewport(grid::viewport(layout.pos.row = 3, layout.pos.col = 1:3))
  grid::grid.draw(legend)
  grid::popViewport(2)
}
stem <- file.path(out, "japan_expoff_import_maps_slide")
cairo_pdf(paste0(stem, ".pdf"), width = 15, height = 8.3)
draw()
dev.off()
png(paste0(stem, ".png"), width = 15, height = 8.3, units = "in", res = 240, type = "cairo")
draw()
dev.off()
