# ------------------------------------------------------------------------------
# File:    R/entangle_functions.R
# Project: Edmonton, Unobserved
# Purpose: Functions that describe each square of the city by its power lines and
#          pair it with the most similar square across the river. Nothing runs
#          when this file is sourced, so the script and the tests can share it.
# Used by: R/04_entangle_areas.R, tests/testthat/test-entangle.R
# Needs:   sf, and R/circuit_functions.R sourced first
# ------------------------------------------------------------------------------

TRAITS <- c("km", "buried", "high_voltage", "on_grid")

cut_pieces <- function(lines, centre, max_m = 100) {
  xy <- sf::st_coordinates(lines)
  same <- which(diff(xy[, "L1"]) == 0)
  from <- xy[same, 1:2, drop = FALSE]
  step <- xy[same + 1, 1:2, drop = FALSE] - from
  length_m <- sqrt(rowSums(step^2))
  parts <- pmax(1, ceiling(length_m / max_m))
  row <- rep(seq_along(same), parts)
  middle <- (sequence(parts) - 0.5) / parts[row]
  angle <- (atan2(step[, 2], step[, 1]) * 180 / pi) %% 90
  line <- xy[same, "L1"][row]
  data.frame(
    x = from[row, 1] + step[row, 1] * middle - centre[1],
    y = from[row, 2] + step[row, 2] * middle - centre[2],
    km = (length_m / parts)[row] / 1000,
    buried = lines$service[line] == "underground",
    high_voltage = lines$voltage_kv[line] > 20,
    on_grid = (pmin(angle, 90 - angle) < 10)[row]
  )
}

describe_areas <- function(pieces, size_m = 1500, min_km = 4) {
  column <- floor(pieces$x / size_m)
  row <- floor(pieces$y / size_m)
  key <- paste(column, row)
  share <- function(flag) as.numeric(tapply(pieces$km * flag, key, sum) / tapply(pieces$km, key, sum))
  first <- match(sort(unique(key)), key)
  areas <- data.frame(
    x = (column[first] + 0.5) * size_m,
    y = (row[first] + 0.5) * size_m,
    km = as.numeric(tapply(pieces$km, key, sum)),
    buried = share(pieces$buried),
    high_voltage = share(pieces$high_voltage),
    on_grid = share(pieces$on_grid)
  )
  areas <- areas[areas$km >= min_km, ]
  areas <- areas[order(areas$y, areas$x), ]
  rownames(areas) <- NULL
  areas
}

is_north <- function(areas, river_xy) {
  first <- river_xy[1, ]
  last <- river_xy[nrow(river_xy), ]
  far <- 1e5
  bank <- rbind(
    c(-far, first[2] - far / 5), river_xy, c(far, last[2] + far / 5),
    c(far, 2 * far), c(-far, 2 * far), c(-far, first[2] - far / 5)
  )
  side <- sf::st_sfc(sf::st_polygon(list(unname(bank))))
  points <- sf::st_as_sf(areas[c("x", "y")], coords = c("x", "y"))
  lengths(sf::st_within(points, side)) > 0
}

difference <- function(areas, north) {
  traits <- scale(as.matrix(areas[TRAITS]))
  traits[is.na(traits)] <- 0
  as.matrix(dist(traits))[north, !north, drop = FALSE]
}

pair_areas <- function(areas, north, max_gap = 1.5) {
  gap <- difference(areas, north)
  ids_north <- which(north)
  ids_south <- which(!north)
  partner <- rep(NA_integer_, nrow(areas))
  for (cell in order(gap)) {
    if (gap[cell] > max_gap) break
    a <- ids_north[(cell - 1) %% nrow(gap) + 1]
    b <- ids_south[(cell - 1) %/% nrow(gap) + 1]
    if (is.na(partner[a]) && is.na(partner[b])) {
      partner[a] <- b
      partner[b] <- a
    }
  }
  partner
}

pair_gap <- function(areas, partner) {
  traits <- scale(as.matrix(areas[TRAITS]))
  traits[is.na(traits)] <- 0
  sqrt(rowSums((traits - traits[partner, , drop = FALSE])^2))
}
