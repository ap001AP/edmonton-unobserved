# ------------------------------------------------------------------------------
# File:    tests/testthat/test-export.R
# Project: Edmonton, Unobserved
# Purpose: Test the page export on small made-up lines, then check that the real
#          exported files match the cleaned circuits. The real-data checks are
#          skipped if the files do not exist yet.
# Run:     From the project root, testthat::test_dir("tests/testthat")
# Needs:   install.packages(c("testthat", "sf", "jsonlite"))
# ------------------------------------------------------------------------------

library(testthat)
suppressPackageStartupMessages(library(sf))
root <- test_path("..", "..")
source(file.path(root, "R", "circuit_functions.R"))
source(file.path(root, "R", "export_functions.R"))

metres_line <- function(xy) st_linestring(matrix(xy, ncol = 2, byrow = TRUE))

test_that("a line survives encoding and decoding", {
  xy <- rbind(c(1000, 2000), c(1010, 1995), c(1500, 1995))
  code <- encode_line(xy, centre = c(900, 1900))
  expect_equal(code, c(100L, 100L, 10L, -5L, 490L, 0L))
  expect_equal(decode_line(code, c(900, 1900)), xy)
})

test_that("rounding never drifts along a long line", {
  xy <- cbind(seq(0, 400, by = 0.4), seq(0, 600, by = 0.6))
  end <- tail(decode_line(encode_line(xy, c(0, 0)), c(0, 0)), 1)
  expect_equal(as.numeric(end), c(400, 600))
})

test_that("lines shorter than the rounding are dropped", {
  expect_null(encode_line(rbind(c(0, 0), c(0.2, 0.1)), c(0, 0)))
})

test_that("nearby crossings group and distant ones stay apart", {
  river <- st_sfc(metres_line(c(0, 0, 5000, 0)), crs = METRES_CRS)
  lines <- st_sf(geometry = st_sfc(
    metres_line(c(100, -50, 100, 50)), metres_line(c(200, -50, 200, 50)),
    metres_line(c(3000, -50, 3000, 50)), metres_line(c(0, 90, 5000, 90)),
    crs = METRES_CRS
  ))
  crossings <- find_crossings(lines, river)
  expect_equal(crossings[order(crossings[, 1]), ], rbind(c(150, 0), c(3000, 0)))
})

test_that("no crossings gives an empty result", {
  river <- st_sfc(metres_line(c(0, 0, 10, 0)), crs = METRES_CRS)
  lines <- st_sf(geometry = st_sfc(metres_line(c(0, 5, 10, 5)), crs = METRES_CRS))
  expect_equal(nrow(find_crossings(lines, river)), 0)
})

page_file <- function(name) {
  path <- file.path(root, "docs", "data", name)
  skip_if_not(file.exists(path), paste(name, "not built yet"))
  path
}
load_clean <- function() {
  path <- file.path(root, "data", "clean", "circuits.gpkg")
  skip_if_not(file.exists(path), "Cleaned circuits not built yet")
  st_transform(st_read(path, quiet = TRUE), METRES_CRS)
}
code_km <- function(code) {
  steps <- matrix(code[-(1:3)], ncol = 2, byrow = TRUE)
  sum(sqrt(rowSums(steps^2))) / 1000
}

test_that("real data: exported km match the cleaned circuits for every class", {
  records <- jsonlite::read_json(page_file("circuits.json"), simplifyVector = FALSE)
  records <- lapply(records, unlist)
  circuits <- load_clean()
  classes <- line_classes(circuits)
  index <- vapply(records, `[`, numeric(1), 1)
  expect_setequal(unique(index), seq_len(nrow(classes)) - 1)
  page_km <- as.numeric(tapply(vapply(records, code_km, numeric(1)), index, sum))
  real_km <- as.numeric(tapply(as.numeric(st_length(circuits)) / 1000, class_index(circuits, classes), sum))
  expect_equal(page_km, real_km, tolerance = 0.005)
})

test_that("real data: the page totals match the cleaned circuits", {
  meta <- jsonlite::read_json(page_file("meta.json"), simplifyVector = TRUE)
  expect_equal(meta$classes, summarise_circuits(load_clean()))
})

test_that("real data: every crossing sits on the river path", {
  meta <- jsonlite::read_json(page_file("meta.json"), simplifyVector = TRUE)
  river <- st_linestring(meta$river)
  points <- st_cast(st_sfc(st_multipoint(meta$crossings)), "POINT")
  expect_gt(length(points), 1)
  expect_lt(max(st_distance(points, st_sfc(river))), 150)
})
