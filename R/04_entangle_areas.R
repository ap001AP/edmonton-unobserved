# ------------------------------------------------------------------------------
# File:    R/04_entangle_areas.R
# Project: Edmonton, Unobserved
# Purpose: Split the city into 1.5 km squares, describe each one by its power
#          lines, and pair it with its closest match across the river.
# Method:  Four traits per square: km of line, share buried, share above 20 kV,
#          and share running along the street grid. Each trait is standardized.
#          The most similar pair is matched first, then the next, until one side
#          of the river runs out or nothing similar enough is left. Every
#          square has at most one partner.
# Input:   data/clean/circuits.gpkg, data/reference/river.csv
# Output:  docs/data/pairs.json, output/04_pairs.csv
# Run:     From the project root, source("R/04_entangle_areas.R")
# Needs:   install.packages(c("sf", "jsonlite"))
# ------------------------------------------------------------------------------

library(sf)
source("R/circuit_functions.R")
source("R/export_functions.R")
source("R/entangle_functions.R")

clean_path <- "data/clean/circuits.gpkg"
if (!file.exists(clean_path)) stop("Run R/02_clean_circuits.R first.", call. = FALSE)
dir.create("docs/data", recursive = TRUE, showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

size_m <- 1500
centre <- centre_metres()
circuits <- st_transform(st_read(clean_path, quiet = TRUE), METRES_CRS)
river_xy <- sweep(st_coordinates(read_river("data/reference/river.csv"))[, 1:2], 2, centre)

pieces <- cut_pieces(circuits, centre)
areas <- describe_areas(pieces, size_m)
areas$north <- is_north(areas, river_xy)
areas$partner <- pair_areas(areas, areas$north)
areas$gap <- pair_gap(areas, areas$partner)
areas$apart_km <- sqrt((areas$x - areas$x[areas$partner])^2 + (areas$y - areas$y[areas$partner])^2) / 1000

page <- data.frame(
  x = areas$x, y = areas$y, km = round(areas$km, 1),
  buried = round(100 * areas$buried),
  partner = ifelse(is.na(areas$partner), -1L, areas$partner - 1L)
)
jsonlite::write_json(list(size_m = size_m, areas = page), "docs/data/pairs.json", auto_unbox = TRUE, digits = 1)
write.csv(areas, "output/04_pairs.csv", row.names = FALSE)

paired <- areas[!is.na(areas$partner), ]
cat("Squares:        ", nrow(areas), "(", sum(areas$north), "north,", sum(!areas$north), "south )\n")
cat("Pairs:          ", nrow(paired) / 2, "\n")
cat("Without partner:", sum(is.na(areas$partner)), "\n")
cat("Typical difference in share buried:",
    round(100 * median(abs(paired$buried - areas$buried[paired$partner])), 1), "points\n")
cat("Typical distance apart:", round(median(paired$apart_km), 1), "km\n")
