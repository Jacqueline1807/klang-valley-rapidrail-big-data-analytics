# =============================================================
# Report figure: station demand map with a city-centre close-up,
# so the names of the ten busiest stations do not overlap.
# Run after main_member2.R, from the project folder:
#   source("scripts/report_figure_demand_map.R")
# =============================================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.
library(dplyr)
library(ggplot2)
library(patchwork)

stations <- read.csv("outputs/tables/station_demand_profiles.csv") %>%
  arrange(desc(average_ridership))          # small circles are drawn last, on top

# Reuse the project's line colours (defined in 30_setup_and_validation.R)
setup <- parse("scripts/30_setup_and_validation.R")
is_colours <- vapply(setup, function(e) is.call(e) && identical(e[[1]], as.name("<-")) &&
                       identical(e[[2]], as.name("line_colours")), logical(1))
eval(setup[is_colours][[1]])

centre <- list(x = c(101.660, 101.742), y = c(3.108, 3.172))

# Label positions set by hand; Bukit Bintang covers its MRT and Monorail stations
labels <- data.frame(
  origin = c("KG18: Bukit Bintang", "KJ10: KLCC", "KJ15: KL Sentral", "KG20: Tun Razak Exchange",
             "KJ09: Ampang Park", "KJ17: Abdullah Hukum", "KG22: Maluri", "KJ14: Pasar Seni",
             "KG15: Muzium Negara"),
  label = c("Bukit Bintang\n(MRT and Monorail)", "KLCC", "KL Sentral", "Tun Razak\nExchange",
            "Ampang Park", "Abdullah Hukum", "Maluri", "Pasar Seni", "Muzium Negara"),
  lx = c(101.7045, 101.7060, 101.6940, 101.7340, 101.7320, 101.6730, 101.7340, 101.6830, 101.6735),
  ly = c(3.1280, 3.1695, 3.1205, 3.1480, 3.1570, 3.1115, 3.1165, 3.1500, 3.1395)
) %>% inner_join(stations, by = "origin")
stopifnot(nrow(labels) == 9)

base_map <- function(data) {
  ggplot(data, aes(longitude, latitude)) +
    geom_point(aes(size = average_ridership, colour = rail_line), alpha = 0.75) +
    scale_colour_manual(values = line_colours, name = "Railway line") +
    scale_size_area(max_size = 11, limits = c(0, 24000), breaks = c(5000, 10000, 20000),
                    labels = scales::comma, name = "Average daily trips") +
    theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(), plot.title = element_text(size = 13, face = "bold"),
          axis.text = element_text(size = 9)) +
    guides(colour = guide_legend(order = 1, nrow = 2, override.aes = list(size = 4)),
           size = guide_legend(order = 2))
}

network <- base_map(stations) +
  annotate("rect", xmin = centre$x[1], xmax = centre$x[2], ymin = centre$y[1], ymax = centre$y[2],
           fill = NA, colour = "grey20", linewidth = 0.6) +
  coord_quickmap() +
  labs(title = "(a) Whole network", x = "Longitude (°E)", y = "Latitude (°N)")

city <- base_map(stations) +
  geom_segment(data = labels, aes(x = lx, y = ly, xend = longitude, yend = latitude),
               colour = "grey25", linewidth = 0.4) +
  geom_label(data = labels, aes(lx, ly, label = label), size = 3.1, lineheight = 0.9,
             linewidth = 0, fill = "white", alpha = 0.9) +
  coord_quickmap(xlim = centre$x, ylim = centre$y, expand = FALSE) +
  scale_x_continuous(breaks = c(101.68, 101.70, 101.72)) +
  labs(title = "(b) City centre (boxed area)", x = "Longitude (°E)", y = NULL) +
  theme(panel.border = element_rect(fill = NA, colour = "grey20"))

figure <- network + city + plot_layout(widths = c(1, 1.15), guides = "collect") &
  theme(legend.position = "bottom", legend.box = "vertical", legend.spacing.y = unit(0, "pt"))

dir.create("outputs/report_figures", showWarnings = FALSE)
ggsave("outputs/report_figures/station_demand_map.png", figure,
       width = 10, height = 6.2, dpi = 300, bg = "white")
