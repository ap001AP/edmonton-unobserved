# ------------------------------------------------------------------------------
# File:    R/05_build_alert_night.R
# Project: Edmonton, Unobserved
# Purpose: Build the data for the night of January 13, 2024, when Alberta came
#          close to rotating outages, and measure how Edmonton responded.
# Input:   data/raw/  AESO "Planning Area Load - Hourly - 2024" (zip or csv)
#          data/raw/  Environment Canada hourly data, Edmonton Blatchford, 01-2024
#          data/reference/alert_night_events.csv
# Output:  docs/data/night.json, output/05_alert_night.png
# Notes:   Load is metered load for AESO's Edmonton planning area. Each value is
#          an average for the hour that starts at the time shown. The 6:44 p.m.
#          alert therefore falls inside the 6 p.m. hour. "Usual" is the median of
#          the other December, January, and February evenings in 2024. The danger
#          column in the events file is imagined and only drives the animation.
# Run:     From the project root, source("R/05_build_alert_night.R")
# Needs:   install.packages(c("ggplot2", "jsonlite"))
# ------------------------------------------------------------------------------

library(ggplot2)
source("R/night_functions.R")

night <- as.Date("2024-01-13")
mw_per_light <- 3
dir.create("docs/data", recursive = TRUE, showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

load <- read_load(find_raw("planning.*area.*load.*2024"))
temperature <- read_temperature(find_raw("climate_hourly.*01-2024"))
events <- read.csv("data/reference/alert_night_events.csv")

hours <- merge(load[load$date == night, ], temperature, by = c("date", "hour"))
hours <- hours[order(hours$hour), ]
usual <- usual_evening(load, night)
result <- compare_evening(load, night)

minutes <- function(time) as.integer(substr(time, 1, 2)) * 60L + as.integer(substr(time, 4, 5))
jsonlite::write_json(
  list(
    mw_per_light = mw_per_light,
    load = round(hours$load),
    temp = hours$temp,
    usual = data.frame(hour = usual$hour, load = round(usual$load)),
    change_pct = round(result$change_pct, 1),
    usual_pct = round(result$usual_pct, 1),
    events = data.frame(at = minutes(events$time), danger = events$danger, text = events$text)
  ),
  "docs/data/night.json", auto_unbox = TRUE
)

cat("Load, 6 p.m. to 7 p.m.: ", round(result$change_mw), "MW (", round(result$change_pct, 1), "% )\n")
cat("Usual winter evening:   ", round(result$usual_pct, 1), "%\n")
cat("Rank, winter evenings:  ", result$rank, "of", result$evenings, "\n")

chart <- ggplot(hours[hours$hour >= 12, ], aes(hour + 0.5, load)) +
  geom_line(data = usual, colour = "#A9B6CA", linewidth = 0.9, linetype = "22") +
  geom_line(colour = "#FEE440", linewidth = 1.3) +
  geom_point(colour = "#FEE440", size = 2) +
  geom_vline(xintercept = 18 + 44 / 60, colour = "#F15BB5", linewidth = 0.4) +
  annotate("text", x = 18.6, y = min(hours$load[hours$hour >= 12]), label = "Alert sent at 6:44 p.m.",
           colour = "#F15BB5", hjust = 1, vjust = 0, size = 3.6) +
  annotate("text", x = 20.7, y = usual$load[usual$hour == 20] + 22, label = "Usual winter evening",
           colour = "#A9B6CA", hjust = 0, size = 3.6) +
  scale_x_continuous(breaks = seq(12, 24, 2), limits = c(12, 24), labels = c("Noon", paste(seq(2, 10, 2), "p.m."), "Midnight")) +
  scale_y_continuous(labels = function(x) paste(format(x, big.mark = ","), "MW")) +
  labs(
    title = "Edmonton answered the alert",
    subtitle = paste0("Load fell ", abs(round(result$change_pct, 1)), "% from the 6 p.m. hour to the 7 p.m. hour. ",
                      "The usual drop is ", abs(round(result$usual_pct, 1)), "%."),
    x = NULL, y = NULL,
    caption = "January 13, 2024. Hourly averages, plotted mid-hour. AESO Edmonton planning area."
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "#060911", colour = NA),
    panel.grid.major = element_line(colour = "#18233A", linewidth = 0.3),
    panel.grid.minor = element_blank(),
    text = element_text(colour = "#F1F5F9"),
    axis.text = element_text(colour = "#A9B6CA"),
    plot.caption = element_text(colour = "#A9B6CA"),
    plot.title = element_text(face = "bold", size = 18),
    plot.margin = margin(16, 20, 12, 14)
  )
ggsave("output/05_alert_night.png", chart, width = 9, height = 5, dpi = 200)
