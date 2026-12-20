# =============================================================
# Report figure: adjusted associations with readable labels.
# Run after main_member2.R, from the project folder:
#   source("scripts/report_figure_adjusted_associations.R")
# Reads the saved model results, so no model is re-estimated.
# =============================================================
# AI assistance: this script was written with the help of Claude (Anthropic) and reviewed by Member 2.
library(dplyr)
library(ggplot2)

results <- read.csv("outputs/tables/association_model_results.csv")

# Which model term each label comes from. The rail x bus interaction is left
# out because it rests on three dates only (stated in the figure caption).
labels <- data.frame(
  key = c("A|is_weekend", "A|holiday_any_region", "B|primary_reportTRUE",
          "C2|station_mention_exposureTRUE", "C3|line_report_exposureTRUE",
          "C1|local_issue_exposureTRUE", "D|bus_exposureTRUE",
          "E|regional_primary_reportTRUE"),
  label = c("Weekend", "Public holiday", "Main disruption report",
            "Station named in report", "Line named in report",
            "Local issue at station", "Bus-related report",
            "Region-wide report")
)

plot_data <- results %>%
  mutate(key = paste(sub("^(A2|C[1-3]|[A-E]).*$", "\\1", model), term, sep = "|")) %>%
  inner_join(labels, by = "key") %>%
  mutate(label = factor(label, levels = rev(labels$label)),
         result = if_else(p.value < 0.05, "Significant (p < 0.05)", "Not significant"))
stopifnot(nrow(plot_data) == nrow(labels))

figure <- ggplot(plot_data, aes(percentage_difference, label, colour = result)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "grey30") +
  geom_errorbar(aes(xmin = percentage_lower, xmax = percentage_upper),
                width = 0.2, linewidth = 0.8, orientation = "y") +
  geom_point(size = 3.2) +
  scale_colour_manual(values = c("Not significant" = "grey45",
                                 "Significant (p < 0.05)" = "#C76B40")) +
  labs(x = "Adjusted difference in ridership (%), with 95% confidence interval",
       y = NULL, colour = NULL) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "bottom", panel.grid.minor = element_blank())

dir.create("outputs/report_figures", showWarnings = FALSE)
ggsave("outputs/report_figures/adjusted_associations.png", figure,
       width = 9, height = 4.8, dpi = 300, bg = "white")
print(plot_data %>% select(label, percentage_difference, percentage_lower, percentage_upper, p.value))
