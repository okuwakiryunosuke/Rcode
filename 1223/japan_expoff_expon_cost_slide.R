library(ggplot2)
d <- read.csv("C:/R/1214/japan_export_policy_three_way/japan_discounted_cost_by_period.csv")
targets <- c("Default", paste0(seq(60, 100, 10), "%"))
policies <- c("Default", "All exports off", "Fossil exports off")
periods <- c("2021-2030", "2031-2040", "2041-2050")
d <- subset(d, policy %in% policies)
stopifnot(nrow(d) == 33)
d$target <- factor(d$target, targets)
d$policy <- factor(d$policy, policies)
d$period <- factor(d$period, periods)
d$x <- as.integer(d$target) + c(0, -.19, .19)[as.integer(d$policy)]
p <- ggplot(d, aes(x, discounted, fill = policy, alpha = period, group = period)) +
  geom_col(width = .34, position = position_stack(reverse = TRUE)) +
  scale_fill_manual(NULL, values = c("#555555", "#1764AA", "#C45200"),
                    labels = c("Default", "ExpOff", "ExpOn")) +
  scale_alpha_manual(NULL, values = c(.38, .67, 1)) +
  scale_x_continuous(breaks = seq_along(targets), labels = targets) +
  scale_y_continuous(expand = expansion(mult = c(0, .06))) +
  guides(fill = guide_legend(order = 1, override.aes = list(alpha = 1)),
         alpha = guide_legend(order = 2, override.aes = list(fill = "#555555"))) +
  labs(title = "Cumulative additional energy system cost",
       subtitle = "2021-2050 vs. Ref | 5% discount rate",
       x = "Self-sufficiency target", y = "Billion 2010 USD") +
  theme_bw(base_size = 18) +
  theme(legend.position = "bottom", legend.box = "horizontal",
        legend.text = element_text(size = 14), panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(), plot.title = element_text(face = "bold", size = 21),
        axis.text = element_text(size = 17), axis.title = element_text(size = 18))
stem <- "C:/AIM/AIMEnduse-master/output/1215/japan_expoff_expon_cost_slide"
ggsave(paste0(stem, ".png"), p, width = 12, height = 6, dpi = 240, bg = "white")
ggsave(paste0(stem, ".pdf"), p, width = 12, height = 6, device = cairo_pdf)
