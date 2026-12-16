# ------------------------------------------------------------------------------
# File:    R/02_clean_circuits.R
# Project: Edmonton, Unobserved
# Purpose: Clean the raw circuit lines: tidy the fields, remove duplicates, join
#          connected pieces, and simplify the shapes to within 5 metres.
# Input:   data/raw/circuits.geojson
# Output:  data/clean/circuits.gpkg, output/02_cleaning_log.csv,
#          output/02_circuits_summary.csv, output/02_circuits_preview.png
# Run:     From the project root, source("R/02_clean_circuits.R")
# Needs:   install.packages(c("sf", "ggplot2"))
# ------------------------------------------------------------------------------

library(sf)
library(ggplot2)
source("R/circuit_functions.R")

raw_path <- "data/raw/circuits.geojson"
clean_path <- "data/clean/circuits.gpkg"

if (!file.exists(raw_path)) stop("Run R/01_get_circuits.R first.", call. = FALSE)
dir.create("data/clean", recursive = TRUE, showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

log_step <- function(step, lines) {
  row <- data.frame(
    step = step,
    lines = nrow(lines),
    points = count_points(lines),
    km = round(total_km(lines), 1)
  )
  cat(sprintf("%-18s %8d lines %9d points %10.1f km\n", step, row$lines, row$points, row$km))
  row
}

raw <- st_read(raw_path, quiet = TRUE)

cat("Raw values\n")
for (field in c("service", "voltage", "phase")) {
  cat(field, "\n")
  print(table(raw[[field]], useNA = "ifany", dnn = NULL))
}
cat("\n")

split <- split_lines(tidy_fields(raw))
log <- log_step("Split into lines", split)

unique_lines <- drop_duplicates(split)
log <- rbind(log, log_step("Duplicates removed", unique_lines))

joined <- join_lines(unique_lines)
log <- rbind(log, log_step("Pieces joined", joined))

circuits <- simplify_lines(joined)
log <- rbind(log, log_step("Simplified", circuits))

circuits <- st_transform(circuits, 4326)
st_write(circuits, clean_path, delete_dsn = TRUE, quiet = TRUE)

summary <- summarise_circuits(st_transform(circuits, METRES_CRS))
write.csv(log, "output/02_cleaning_log.csv", row.names = FALSE)
write.csv(summary, "output/02_circuits_summary.csv", row.names = FALSE)

cat("\nSummary\n")
print(summary, row.names = FALSE)

preview <- ggplot(circuits) +
  geom_sf(aes(colour = service), linewidth = 0.15) +
  scale_colour_manual(
    values = c(overhead = "#00F5D4", underground = "#9B5DE5"),
    na.value = "#FEE440", name = NULL
  ) +
  guides(colour = guide_legend(override.aes = list(linewidth = 1))) +
  theme_void() +
  theme(
    plot.background = element_rect(fill = "#060911", colour = NA),
    legend.text = element_text(colour = "#F1F5F9"),
    legend.position = "bottom"
  )

ggsave("output/02_circuits_preview.png", preview, width = 10, height = 10.5, dpi = 200)
cat("\nSaved", clean_path, "(", round(file.size(clean_path) / 1024^2, 1), "MB )\n")
