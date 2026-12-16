# ------------------------------------------------------------------------------
# File:    R/export_functions.R
# Project: Edmonton, Unobserved
# Purpose: Functions that turn the cleaned circuits into small files the page can
#          read, and find where real lines cross the river. Nothing runs when
#          this file is sourced, so the export script and the tests can share it.
# Used by: R/03_export_page_data.R, tests/testthat/test-export.R
# Needs:   sf, and R/circuit_functions.R sourced first
# ------------------------------------------------------------------------------

MAP_CENTRE <- c(lon = -113.50, lat = 53.525)

centre_metres <- function() {
  point <- sf::st_sfc(sf::st_point(unname(MAP_CENTRE)), crs = 4326)
  as.numeric(sf::st_coordinates(sf::st_transform(point, METRES_CRS))[1, 1:2])
}

line_classes <- function(lines) {
  classes <- unique(sf::st_drop_geometry(lines)[c("service", "voltage_kv")])
  classes <- classes[order(classes$service, classes$voltage_kv), ]
  rownames(classes) <- NULL
  classes
}

class_index <- function(lines, classes) {
  match(paste(lines$service, lines$voltage_kv), paste(classes$service, classes$voltage_kv)) - 1L
}

encode_line <- function(xy, centre) {
  metres <- round(sweep(xy[, 1:2, drop = FALSE], 2, centre))
  steps <- apply(metres, 2, diff)
  steps <- matrix(steps, ncol = 2)
  steps <- steps[rowSums(abs(steps)) > 0, , drop = FALSE]
  if (nrow(steps) == 0) return(NULL)
  as.integer(c(metres[1, ], t(steps)))
}

decode_line <- function(code, centre) {
  steps <- matrix(code, ncol = 2, byrow = TRUE)
  sweep(apply(steps, 2, cumsum), 2, centre, "+")
}

encode_lines <- function(lines, classes, centre = centre_metres()) {
  lines <- sf::st_transform(lines, METRES_CRS)
  index <- class_index(lines, classes)
  codes <- lapply(sf::st_geometry(lines), function(line) encode_line(unclass(line), centre))
  records <- Map(function(i, code) if (!is.null(code)) c(i, code), index, codes)
  Filter(Negate(is.null), unname(records))
}

write_records <- function(records, path) {
  rows <- vapply(records, function(r) paste0("[", paste(r, collapse = ","), "]"), character(1))
  writeLines(paste0("[\n", paste(rows, collapse = ",\n"), "\n]"), path)
}

read_river <- function(path) {
  points <- as.matrix(read.csv(path)[c("lon", "lat")])
  line <- sf::st_sfc(sf::st_linestring(unname(points)), crs = 4326)
  sf::st_transform(line, METRES_CRS)
}

find_crossings <- function(lines, river, gap_m = 350) {
  lines <- sf::st_transform(lines, METRES_CRS)
  hits <- sf::st_geometry(lines)[lengths(sf::st_intersects(lines, river)) > 0]
  if (length(hits) == 0) return(matrix(numeric(), ncol = 2))
  touch <- suppressWarnings(sf::st_intersection(hits, river))
  touch <- sf::st_cast(touch, "MULTIPOINT")
  points <- sf::st_coordinates(touch)[, 1:2, drop = FALSE]
  if (nrow(points) == 1) return(unname(points))
  group <- cutree(hclust(dist(points), method = "single"), h = gap_m)
  unname(cbind(tapply(points[, 1], group, mean), tapply(points[, 2], group, mean)))
}
