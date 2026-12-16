# ------------------------------------------------------------------------------
# File:    tests/testthat/test-circuits.R
# Project: Edmonton, Unobserved
# Purpose: Test the cleaning functions on small made-up lines, then check the
#          real cleaned circuits. The real-data checks are skipped if the
#          cleaned file does not exist yet.
# Run:     From the project root, testthat::test_dir("tests/testthat")
# Needs:   install.packages(c("testthat", "sf"))
# ------------------------------------------------------------------------------

library(testthat)
suppressPackageStartupMessages(library(sf))
root <- test_path("..", "..")
source(file.path(root, "R", "circuit_functions.R"))

make_lines <- function(..., service = "overhead", voltage_kv = 15, phase = 3L) {
  shapes <- lapply(list(...), function(xy) st_linestring(matrix(xy, ncol = 2, byrow = TRUE)))
  st_sf(
    service = service, voltage_kv = voltage_kv, phase = phase,
    geometry = st_sfc(shapes, crs = METRES_CRS)
  )
}

test_that("voltage text becomes a number", {
  expect_equal(parse_voltage(c("25 kV", "15kV", "4.16 KV")), c(25, 15, 4.16))
  expect_true(all(is.na(parse_voltage(c("unknown", "", NA)))))
})

test_that("phase N/A becomes missing and anything unexpected stops", {
  expect_identical(parse_phase(c("1", " 3 ", "N/A", NA)), c(1L, 3L, NA, NA))
  expect_error(parse_phase(c("1", "7")), "Unexpected phase values: 7")
})

test_that("a missing column stops the cleaning", {
  expect_error(tidy_fields(make_lines(c(0, 0, 10, 0))), "Missing columns: voltage")
})

test_that("multi-part rows split without losing length", {
  shape <- st_multilinestring(list(
    matrix(c(-113.50, 53.50, -113.49, 53.50), ncol = 2, byrow = TRUE),
    matrix(c(-113.48, 53.50, -113.47, 53.51), ncol = 2, byrow = TRUE)
  ))
  raw <- st_sf(service = "Overhead", voltage_kv = 15, phase = 3L, geometry = st_sfc(shape, crs = 4326))
  lines <- split_lines(raw)
  expect_equal(nrow(lines), 2)
  expect_equal(total_km(lines), total_km(st_transform(raw, METRES_CRS)))
})

test_that("copies are removed even when drawn backwards", {
  lines <- make_lines(c(0, 0, 10, 0), c(10, 0, 0, 0), c(0, 0, 10, 0), c(0, 5, 10, 5))
  expect_equal(nrow(drop_duplicates(lines)), 2)
})

test_that("different circuits on the same path are both kept", {
  lines <- make_lines(c(0, 0, 10, 0), c(0, 0, 10, 0), voltage_kv = c(15, 25))
  expect_equal(nrow(drop_duplicates(lines)), 2)
})

test_that("connected pieces join and junctions stay put", {
  chain <- join_lines(make_lines(c(0, 0, 10, 0), c(10, 0, 20, 0)))
  expect_equal(nrow(chain), 1)
  expect_equal(total_km(chain), 0.02)
  junction <- join_lines(make_lines(c(0, 0, 10, 0), c(10, 0, 20, 0), c(10, 0, 10, 10)))
  expect_equal(nrow(junction), 3)
})

test_that("overhead and underground pieces never join", {
  lines <- make_lines(c(0, 0, 10, 0), c(10, 0, 20, 0), service = c("overhead", "underground"))
  expect_setequal(join_lines(lines)$service, c("overhead", "underground"))
})

test_that("simplifying drops wiggles but keeps the ends", {
  line <- make_lines(c(0, 0, 50, 1, 100, 0))
  result <- simplify_lines(line)
  expect_equal(unname(st_coordinates(result)[, 1:2]), rbind(c(0, 0), c(100, 0)))
})

test_that("the summary accounts for every line and kilometre", {
  lines <- make_lines(c(0, 0, 1000, 0), c(0, 5, 2000, 5), c(0, 9, 3000, 9),
                      service = c("overhead", "underground", "overhead"))
  result <- summarise_circuits(lines)
  expect_equal(result$lines, c(2L, 1L))
  expect_equal(result$km, c(4, 2))
})

clean_path <- file.path(root, "data", "clean", "circuits.gpkg")
log_path <- file.path(root, "output", "02_cleaning_log.csv")
load_clean <- function() {
  skip_if_not(file.exists(clean_path), "Cleaned circuits not built yet")
  st_read(clean_path, quiet = TRUE)
}

test_that("real data: every field has a known value", {
  circuits <- load_clean()
  expect_setequal(unique(circuits$service), c("overhead", "underground"))
  expect_false(anyNA(circuits$voltage_kv))
  expect_true(all(circuits$voltage_kv > 0 & circuits$voltage_kv <= 500, na.rm = TRUE))
  expect_true(all(circuits$phase %in% c(1:3, NA)))
})

test_that("real data: every shape is a usable line", {
  circuits <- load_clean()
  expect_true(all(st_geometry_type(circuits) == "LINESTRING"))
  expect_false(any(st_is_empty(circuits)))
  expect_equal(st_crs(circuits)$epsg, 4326L)
})

test_that("real data: every line is in the Edmonton area", {
  box <- st_bbox(load_clean())
  expect_gte(box[["xmin"]], AREA_BOUNDS[["xmin"]])
  expect_gte(box[["ymin"]], AREA_BOUNDS[["ymin"]])
  expect_lte(box[["xmax"]], AREA_BOUNDS[["xmax"]])
  expect_lte(box[["ymax"]], AREA_BOUNDS[["ymax"]])
})

test_that("real data: cleaning kept the total length", {
  skip_if_not(file.exists(log_path), "Cleaning log not built yet")
  km <- with(read.csv(log_path), setNames(km, step))
  expect_equal(km[["Pieces joined"]], km[["Duplicates removed"]], tolerance = 0.001)
  expect_equal(km[["Simplified"]], km[["Duplicates removed"]], tolerance = 0.02)
})