# ------------------------------------------------------------------------------
# File:    R/circuit_functions.R
# Project: Edmonton, Unobserved
# Purpose: Functions that clean EPCOR's circuit lines. Nothing runs when this
#          file is sourced, so the cleaning script and the tests can share it.
# Used by: R/02_clean_circuits.R, tests/testthat/test-circuits.R
# Needs:   sf
# ------------------------------------------------------------------------------

METRES_CRS <- 3776
AREA_BOUNDS <- c(xmin = -113.75, ymin = 53.32, xmax = -113.25, ymax = 53.74)

parse_voltage <- function(x) {
  number <- sub("^\\s*([0-9]+(\\.[0-9]+)?)\\s*kV\\s*$", "\\1", x, ignore.case = TRUE)
  suppressWarnings(as.numeric(number))
}

parse_phase <- function(x) {
  x <- toupper(trimws(x))
  unexpected <- setdiff(x, c("1", "2", "3", "N/A", NA))
  if (length(unexpected) > 0) {
    stop("Unexpected phase values: ", paste(unexpected, collapse = ", "), call. = FALSE)
  }
  as.integer(ifelse(x %in% "N/A", NA, x))
}

tidy_fields <- function(circuits) {
  missing <- setdiff(c("service", "voltage", "phase"), names(circuits))
  if (length(missing) > 0) {
    stop("Missing columns: ", paste(missing, collapse = ", "), call. = FALSE)
  }
  sf::st_sf(
    service = tolower(trimws(circuits$service)),
    voltage_kv = parse_voltage(circuits$voltage),
    phase = parse_phase(circuits$phase),
    geometry = sf::st_geometry(circuits)
  )
}

split_lines <- function(circuits) {
  circuits <- circuits[!sf::st_is_empty(circuits), ]
  circuits <- sf::st_cast(circuits, "MULTILINESTRING", warn = FALSE)
  lines <- sf::st_cast(circuits, "LINESTRING", warn = FALSE)
  lines <- sf::st_transform(lines, METRES_CRS)
  lines <- lines[as.numeric(sf::st_length(lines)) > 0, ]
  rownames(lines) <- NULL
  lines
}

line_key <- function(geometry) {
  vapply(geometry, function(line) {
    xy <- round(unclass(line)[, 1:2, drop = FALSE], 2)
    points <- paste(xy[, 1], xy[, 2])
    forward <- paste(points, collapse = ",")
    backward <- paste(rev(points), collapse = ",")
    min(forward, backward)
  }, character(1))
}

drop_duplicates <- function(lines) {
  key <- paste(lines$service, lines$voltage_kv, lines$phase, line_key(sf::st_geometry(lines)))
  lines[!duplicated(key), ]
}

join_lines <- function(lines) {
  group <- paste(lines$service, lines$voltage_kv, lines$phase)
  joined <- lapply(split(seq_len(nrow(lines)), group), function(rows) {
    merged <- sf::st_line_merge(sf::st_combine(sf::st_geometry(lines)[rows]))
    merged <- sf::st_cast(sf::st_cast(merged, "MULTILINESTRING"), "LINESTRING")
    sf::st_sf(
      service = lines$service[rows[1]],
      voltage_kv = lines$voltage_kv[rows[1]],
      phase = lines$phase[rows[1]],
      geometry = merged
    )
  })
  joined <- do.call(rbind, joined)
  rownames(joined) <- NULL
  joined
}

simplify_lines <- function(lines, tolerance_m = 5) {
  lines <- sf::st_simplify(lines, preserveTopology = TRUE, dTolerance = tolerance_m)
  lines[!sf::st_is_empty(lines) & as.numeric(sf::st_length(lines)) > 0, ]
}

total_km <- function(lines) sum(as.numeric(sf::st_length(lines))) / 1000

count_points <- function(lines) nrow(sf::st_coordinates(lines))

summarise_circuits <- function(lines) {
  km <- as.numeric(sf::st_length(lines)) / 1000
  groups <- unique(sf::st_drop_geometry(lines)[c("service", "voltage_kv")])
  groups <- groups[order(groups$service, groups$voltage_kv), ]
  id <- function(d) paste(d$service, d$voltage_kv)
  groups$lines <- as.integer(table(factor(id(lines), id(groups))))
  groups$km <- round(as.numeric(tapply(km, factor(id(lines), id(groups)), sum)), 1)
  rownames(groups) <- NULL
  groups
}