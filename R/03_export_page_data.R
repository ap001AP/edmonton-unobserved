# ------------------------------------------------------------------------------
# File:    R/03_export_page_data.R
# Project: Edmonton, Unobserved
# Purpose: Export the cleaned circuits, the river, and the river crossings as
#          small JSON files for the page.
# Input:   data/clean/circuits.gpkg, data/reference/river.csv
# Output:  docs/data/circuits.json  One line per record: class number, start
#                                   point, then steps, in metres from the centre
#          docs/data/meta.json      Classes, km totals, river, and crossings
# Notes:   river.csv is an approximate path traced through the gap that the
#          river valley leaves in the circuit lines. It is not survey data.
# Run:     From the project root, source("R/03_export_page_data.R")
# Needs:   install.packages(c("sf", "jsonlite"))
# ------------------------------------------------------------------------------

library(sf)
source("R/circuit_functions.R")
source("R/export_functions.R")

clean_path <- "data/clean/circuits.gpkg"
if (!file.exists(clean_path)) stop("Run R/02_clean_circuits.R first.", call. = FALSE)
dir.create("docs/data", recursive = TRUE, showWarnings = FALSE)

circuits <- st_transform(st_read(clean_path, quiet = TRUE), METRES_CRS)
river <- read_river("data/reference/river.csv")
centre <- centre_metres()

classes <- line_classes(circuits)
records <- encode_lines(circuits, classes, centre)
write_records(records, "docs/data/circuits.json")

crossings <- find_crossings(circuits, river)
relative <- function(xy) unname(round(sweep(xy[, 1:2, drop = FALSE], 2, centre)))

meta <- list(
  source = "EPCOR Circuit Layer, City of Edmonton Open Data Portal",
  classes = summarise_circuits(circuits),
  river = relative(st_coordinates(river)),
  crossings = relative(crossings)
)
jsonlite::write_json(meta, "docs/data/meta.json", auto_unbox = TRUE, digits = 1)

cat("Lines exported: ", length(records), "\n")
cat("River crossings:", nrow(crossings), "\n")
cat("circuits.json:  ", round(file.size("docs/data/circuits.json") / 1024^2, 2), "MB\n")
