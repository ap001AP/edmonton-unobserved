# ------------------------------------------------------------------------------
# File:    R/night_functions.R
# Project: Edmonton, Unobserved
# Purpose: Functions that read Edmonton's hourly load and temperature and compare
#          the evening of the January 13, 2024 alert with other evenings. Nothing
#          runs when this file is sourced, so the script and tests can share it.
# Used by: R/05_build_alert_night.R, tests/testthat/test-night.R
# ------------------------------------------------------------------------------

EDMONTON_AREA <- 60

find_raw <- function(pattern, folder = "data/raw") {
  found <- list.files(folder, pattern = pattern, full.names = TRUE, ignore.case = TRUE)
  if (length(found) == 0) stop("No file matching '", pattern, "' in ", folder, call. = FALSE)
  found[1]
}

read_load <- function(path, area = EDMONTON_AREA) {
  if (grepl("\\.zip$", path, ignore.case = TRUE)) path <- unzip(path, exdir = tempfile())[1]
  rows <- read.csv(path)
  needed <- c("DT_MPT", "PLANNING_AREA", "Load")
  if (!all(needed %in% names(rows))) stop("Unexpected columns in the AESO file", call. = FALSE)
  rows <- rows[rows$PLANNING_AREA == area, ]
  data.frame(
    date = as.Date(substr(rows$DT_MPT, 1, 10)),
    hour = as.integer(substr(rows$DT_MPT, 12, 13)),
    load = as.numeric(rows$Load)
  )
}

read_temperature <- function(path) {
  rows <- read.csv(path, check.names = FALSE, encoding = "UTF-8")
  time <- rows[["Date/Time (LST)"]]
  data.frame(
    date = as.Date(substr(time, 1, 10)),
    hour = as.integer(substr(time, 12, 13)),
    temp = as.numeric(rows[[grep("^Temp \\(", names(rows), useBytes = TRUE)]])
  )
}

evening_change <- function(load, from = 18, to = 19) {
  pick <- function(h) load[load$hour == h, c("date", "load")]
  both <- merge(pick(from), pick(to), by = "date", suffixes = c("_from", "_to"))
  both$change_mw <- both$load_to - both$load_from
  both$change_pct <- 100 * both$change_mw / both$load_from
  both[order(both$date), ]
}

is_winter <- function(date) format(date, "%m") %in% c("12", "01", "02")

compare_evening <- function(load, night) {
  change <- evening_change(load)
  tonight <- change[change$date == night, ]
  others <- change[change$date != night & is_winter(change$date), ]
  list(
    change_mw = tonight$change_mw,
    change_pct = tonight$change_pct,
    usual_pct = median(others$change_pct),
    rank = sum(others$change_pct < tonight$change_pct) + 1L,
    evenings = nrow(others) + 1L
  )
}

usual_evening <- function(load, night, start = 17, end = 23) {
  winter <- load[is_winter(load$date) & load$date != night, ]
  base <- winter[winter$hour == start, c("date", "load")]
  winter <- merge(winter, base, by = "date", suffixes = c("", "_start"))
  hours <- start:end
  ratio <- vapply(hours, function(h) {
    rows <- winter[winter$hour == h, ]
    median(rows$load / rows$load_start)
  }, numeric(1))
  anchor <- load$load[load$date == night & load$hour == start]
  data.frame(hour = hours, load = anchor * ratio)
}
