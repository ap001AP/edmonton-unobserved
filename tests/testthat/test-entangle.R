# ------------------------------------------------------------------------------
# File:    tests/testthat/test-entangle.R
# Project: Edmonton, Unobserved
# Purpose: Test how squares are described and paired on small made-up examples,
#          then check the real pairs. The real-data checks are skipped if the
#          files do not exist yet.
# Run:     From the project root, testthat::test_dir("tests/testthat")
# Needs:   install.packages(c("testthat", "sf", "jsonlite"))
# ------------------------------------------------------------------------------

library(testthat)
suppressPackageStartupMessages(library(sf))
root <- test_path("..", "..")
for (name in c("circuit_functions.R", "export_functions.R", "entangle_functions.R")) {
  source(file.path(root, "R", name))
}

sample_lines <- function() {
  shapes <- list(
    rbind(c(100, 100), c(1100, 100)), rbind(c(100, 200), c(800, 900)),
    rbind(c(2000, 100), c(2000, 1100))
  )
  st_sf(
    service = c("overhead", "underground", "underground"), voltage_kv = c(15, 25, 15), phase = 3L,
    geometry = st_sfc(lapply(shapes, st_linestring), crs = METRES_CRS)
  )
}

test_that("cutting lines into pieces keeps every kilometre", {
  lines <- sample_lines()
  pieces <- cut_pieces(lines, c(0, 0))
  expect_equal(sum(pieces$km), total_km(lines))
  expect_equal(sum(pieces$km[pieces$buried]), total_km(lines[2:3, ]))
  expect_lte(max(pieces$km), 0.1)
})

test_that("each square gets the right traits", {
  areas <- describe_areas(cut_pieces(sample_lines(), c(0, 0)), size_m = 1500, min_km = 0)
  expect_equal(nrow(areas), 2)
  diagonal <- 0.7 * sqrt(2)
  expect_equal(areas$km, c(1 + diagonal, 1))
  expect_equal(areas$buried, c(diagonal / (1 + diagonal), 1))
  expect_equal(areas$on_grid, c(1 / (1 + diagonal), 1))
  expect_equal(areas$high_voltage, c(diagonal / (1 + diagonal), 0))
})

test_that("north and south of the river are told apart", {
  river <- rbind(c(-1000, -1000), c(0, 0), c(1000, 1000))
  areas <- data.frame(x = c(-500, 500, 0, 0), y = c(500, -500, 900, -900))
  expect_equal(is_north(areas, river), c(TRUE, FALSE, TRUE, FALSE))
})

test_that("the closest match wins and extra squares stay unpaired", {
  areas <- data.frame(km = c(10, 50, 11, 49, 90), buried = c(0, 1, 0, 1, 0.5),
                      high_voltage = 0, on_grid = 1)
  partner <- pair_areas(areas, north = c(TRUE, TRUE, FALSE, FALSE, FALSE))
  expect_equal(partner, c(3L, 4L, 1L, 2L, NA))
})

test_that("squares with nothing similar across the river get no partner", {
  areas <- data.frame(km = c(10, 10, 80), buried = c(0, 0, 1), high_voltage = c(0, 0, 1), on_grid = c(1, 1, 0))
  expect_equal(pair_areas(areas, north = c(TRUE, FALSE, FALSE)), c(2L, 1L, NA))
  expect_equal(pair_areas(areas, north = c(TRUE, TRUE, FALSE)), rep(NA_integer_, 3))
})

load_pairs <- function() {
  path <- file.path(root, "docs", "data", "pairs.json")
  skip_if_not(file.exists(path), "Pairs not built yet")
  jsonlite::read_json(path, simplifyVector = TRUE)
}

test_that("real data: every pair is mutual and crosses the river", {
  pairs <- load_pairs()$areas
  id <- which(pairs$partner >= 0)
  partner <- pairs$partner[id] + 1
  expect_gt(length(id), 50)
  expect_equal(pairs$partner[partner] + 1, id)
  centre <- centre_metres()
  river <- sweep(st_coordinates(read_river(file.path(root, "data", "reference", "river.csv")))[, 1:2], 2, centre)
  north <- is_north(pairs, river)
  expect_true(all(north[id] != north[partner]))
})

test_that("real data: partners are far more alike than random pairs", {
  path <- file.path(root, "output", "04_pairs.csv")
  skip_if_not(file.exists(path), "Pair details not built yet")
  areas <- read.csv(path)
  paired <- areas[!is.na(areas$partner), ]
  random <- median(difference(areas, areas$north))
  expect_lt(median(paired$gap), random / 2)
})

test_that("real data: squares hold nearly all of the line", {
  path <- file.path(root, "data", "clean", "circuits.gpkg")
  skip_if_not(file.exists(path), "Cleaned circuits not built yet")
  km <- total_km(st_transform(st_read(path, quiet = TRUE), METRES_CRS))
  expect_gt(sum(load_pairs()$areas$km), 0.95 * km)
  expect_lte(sum(load_pairs()$areas$km), 1.001 * km)
})
