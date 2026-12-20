# =============================================================
# Report figures: evidence for the weekly cycle, and the ten busiest stations.
# Run after main_member2.R, from the project folder:
#   source("scripts/report_figure_weekly_and_stations.R")
# =============================================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.
library(dplyr)
library(ggplot2)
library(patchwork)
library(arrow)
source("config/analysis_config.R")   # for input_path()

blue <- "#2878B5"; orange <- "#C76B40"
dir.create("outputs/report_figures", showWarnings = FALSE)
small_theme <- theme_minimal(base_size = 12) +
  theme(panel.grid.minor = element_blank(), legend.position = "none",
        plot.title = element_text(size = 12.5, face = "bold"), plot.title.position = "plot")

# ---- Figure: weekly cycle -------------------------------------------
# (a) Weekly pattern separated by STL (123 stations with complete data)
weekly <- read.csv("outputs/tables/stl_weekly_seasonal_profile.csv") %>%
  mutate(day = factor(substr(weekday, 1, 3), levels = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun")))
panel_a <- ggplot(weekly, aes(day, seasonal_effect / 1000, fill = seasonal_effect > 0)) +
  geom_col(width = 0.7) +
  geom_hline(yintercept = 0, colour = "grey30") +
  geom_text(aes(label = sprintf("%+.0f", seasonal_effect / 1000),
                vjust = if_else(seasonal_effect > 0, -0.4, 1.3)), size = 3.5) +
  scale_fill_manual(values = c(`TRUE` = blue, `FALSE` = orange)) +
  scale_y_continuous(expand = expansion(mult = 0.14)) +
  labs(title = "(a) Weekly pattern (strength 0.73)", x = NULL, y = "Thousand trips vs trend") +
  small_theme

# (b) How closely today's ridership follows earlier days, within each station
lags <- read.csv("outputs/tables/lag_relationships.csv") %>%
  mutate(label = factor(c("1 day\n(yesterday)", "7 days", "14 days", "28 days"),
                        levels = c("1 day\n(yesterday)", "7 days", "14 days", "28 days")))
panel_b <- ggplot(lags, aes(label, median_within_station_spearman, fill = label == "7 days")) +
  geom_col(width = 0.65) +
  geom_text(aes(label = sprintf("%.2f", median_within_station_spearman)), vjust = -0.4, size = 3.8) +
  scale_fill_manual(values = c(`TRUE` = blue, `FALSE` = "grey70")) +
  scale_y_continuous(limits = c(0, 0.88), expand = c(0, 0)) +
  labs(title = "(b) Similarity to earlier days", x = NULL, y = "Median Spearman correlation") +
  small_theme

# (c) The record day at Bukit Bintang MRT
bukit_bintang <- read_parquet(input_path("rapidrail_integrated_station_daily_2023_2026.parquet"),
                              col_select = c("date", "origin", "daily_ridership")) %>%
  filter(origin == "KG18: Bukit Bintang")
events <- bukit_bintang %>% filter(format(date, "%m-%d") == "12-31")
stopifnot(max(bukit_bintang$daily_ridership) == 52397)
panel_c <- ggplot(bukit_bintang, aes(date, daily_ridership)) +
  geom_line(colour = blue, linewidth = 0.3) +
  geom_point(data = events, colour = orange, size = 2.6) +
  geom_text(data = events, aes(label = paste0("31 Dec ", format(date, "%Y"), "\n", scales::comma(daily_ridership))),
            hjust = 1.1, size = 3.4, lineheight = 0.9) +
  scale_y_continuous(labels = scales::comma, limits = c(0, 57000)) +
  labs(title = "(c) Daily trips at Bukit Bintang (MRT), with New Year's Eve marked", x = NULL, y = "Trips per day") +
  small_theme

ggsave("outputs/report_figures/weekly_cycle.png", (panel_a + panel_b) / panel_c,
       width = 9, height = 6.2, dpi = 300, bg = "white")

# ---- Figure: ten busiest stations -----------------------------------
top10 <- read.csv("outputs/tables/top10_stations.csv") %>%
  mutate(label = reorder(paste0(station_name, " (", rail_line, ")"), average_ridership),
         top3 = rank(-average_ridership) <= 3)
network_mean <- 3713   # mean trips per station-day, Table 1
station_plot <- ggplot(top10, aes(average_ridership, label, fill = top3)) +
  geom_col(width = 0.68) +
  geom_vline(xintercept = network_mean, linetype = "dashed", colour = "grey20") +
  geom_text(aes(label = scales::comma(average_ridership, accuracy = 1)), hjust = -0.1, size = 3.8) +
  annotate("text", x = network_mean, y = 10.85, label = "Network mean 3,713", size = 3.6, hjust = -0.03) +
  scale_fill_manual(values = c(`TRUE` = orange, `FALSE` = blue)) +
  scale_x_continuous(labels = scales::comma, expand = expansion(mult = c(0, 0.12))) +
  coord_cartesian(ylim = c(1, 10.9), clip = "off") +
  labs(x = "Average trips per day", y = NULL) +
  small_theme
ggsave("outputs/report_figures/top10_stations.png", station_plot, width = 9, height = 4.4, dpi = 300, bg = "white")
