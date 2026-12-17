# ------------------------------------------------------------------------------
# File:    tests/testthat/test-night.R
# Project: Edmonton, Unobserved
# Purpose: Test the evening comparison on small made-up data, then check the real
#          load, temperature, and exported file. The real-data checks are skipped
#          if the files do not exist yet.
# Run:     From the project root, testthat::test_dir("tests/testthat")
# Needs:   install.packages(c("testthat", "jsonlite"))
# ------------------------------------------------------------------------------

library(testthat)
root <- test_path("..", "..")
source(file.path(root, "R", "night_functions.R"))

night <- as.Date("2024-01-13")
make_load <- function() {
  dates <- as.Date(c("2024-01-11", "2024-01-12", "2024-01-13", "2024-07-01"))
  seven <- c(98, 96, 90, 80)
  do.call(rbind, lapply(seq_along(dates), function(i) {
    data.frame(date = dates[i], hour = 17:19, load = c(100, 100, seven[i]))
  }))
}

test_that("the evening change is worked out from 6 p.m. to 7 p.m.", {
  change <- evening_change(make_load())
  expect_equal(change$change_mw, c(-2, -4, -10, -20))
  expect_equal(change$change_pct, c(-2, -4, -10, -20))
})

test_that("usual and rank only look at winter evenings", {
  result <- compare_evening(make_load(), night)
  expect_equal(result$change_pct, -10)
  expect_equal(result$usual_pct, -3)
  expect_equal(result$rank, 1)
  expect_equal(result$evenings, 3)
})

test_that("the usual evening starts where the real one does", {
  usual <- usual_evening(make_load(), night, end = 19)
  expect_equal(usual$hour, 17:19)
  expect_equal(usual$load, c(100, 100, 97))
})

raw_folder <- file.path(root, "data", "raw")
raw_file <- function(pattern) {
  found <- list.files(raw_folder, pattern = pattern, full.names = TRUE, ignore.case = TRUE)
  skip_if(length(found) == 0, paste("No raw file for", pattern))
  found[1]
}

test_that("real data: a full year of hourly load with believable values", {
  load <- read_load(raw_file("planning.*area.*load.*2024"))
  expect_equal(nrow(load), 366 * 24)
  expect_equal(length(unique(load$date)), 366)
  expect_false(anyNA(load))
  expect_true(all(load$load > 500 & load$load < 3000))
})

test_that("real data: hourly temperatures cover all of January", {
  temperature <- read_temperature(raw_file("climate_hourly.*01-2024"))
  expect_equal(nrow(temperature), 31 * 24)
  expect_false(anyNA(temperature))
  expect_true(all(temperature$temp > -50 & temperature$temp < 20))
})

test_that("real data: the alert evening had the sharpest drop of any winter evening", {
  result <- compare_evening(read_load(raw_file("planning.*area.*load.*2024")), night)
  expect_equal(result$rank, 1)
  expect_equal(result$evenings, 91)
  expect_lt(result$change_pct, 2 * result$usual_pct)
})

test_that("real data: the page file matches the raw files for that day", {
  path <- file.path(root, "docs", "data", "night.json")
  skip_if_not(file.exists(path), "night.json not built yet")
  page <- jsonlite::read_json(path, simplifyVector = TRUE)
  load <- read_load(raw_file("planning.*area.*load.*2024"))
  temperature <- read_temperature(raw_file("climate_hourly.*01-2024"))
  expect_equal(page$load, round(load$load[load$date == night]))
  expect_equal(page$temp, temperature$temp[temperature$date == night])
  expect_true(all(diff(page$events$at) > 0))
  expect_equal(max(page$events$danger), 1)
  expect_equal(page$events$at[page$events$danger == 1], 18 * 60 + 44)
})
