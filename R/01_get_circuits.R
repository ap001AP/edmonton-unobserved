# ------------------------------------------------------------------------------
# File:    R/01_get_circuits.R
# Project: Edmonton, Unobserved
# Purpose: Download EPCOR's Circuit Layer from Edmonton's open data portal in
#          small pages, report its structure, and save a quick preview map.
# Source:  https://data.edmonton.ca/dataset/Map-View-Circuit-Layer/xqd4-39pi
# Output:  data/raw/circuits.geojson, output/01_circuits_preview.png
# Run:     From the project root, source("R/01_get_circuits.R")
# Manual:  If the download fails, export the data from the portal page and save
#          it as data/raw/circuits.geojson or data/raw/circuits.csv, then rerun.
# Needs:   install.packages(c("sf", "ggplot2", "jsonlite"))
# ------------------------------------------------------------------------------

library(sf)
library(ggplot2)

options(timeout = 600)

portal <- "https://data.edmonton.ca"
map_id <- "xqd4-39pi"
page_size <- 2000
raw_path <- "data/raw/circuits.geojson"
csv_path <- "data/raw/circuits.csv"
preview_path <- "output/01_circuits_preview.png"

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("output", showWarnings = FALSE)

fetch <- function(url, ext, tries = 3) {
  for (i in seq_len(tries)) {
    path <- tempfile(fileext = ext)
    problem <- tryCatch({
      status <- download.file(url, path, mode = "wb", quiet = TRUE)
      if (status == 0) NULL else paste("status", status)
    }, error = conditionMessage, warning = conditionMessage)
    if (is.null(problem)) return(path)
    Sys.sleep(i)
  }
  stop(problem, call. = FALSE)
}

find_ids <- function() {
  parent <- tryCatch({
    meta <- jsonlite::fromJSON(
      fetch(paste0(portal, "/api/views/", map_id, ".json"), ".json"),
      simplifyVector = FALSE
    )
    layers <- unlist(meta$displayFormat)
    c(meta$modifyingViewUid, grep("^[a-z0-9]{4}-[a-z0-9]{4}$", layers, value = TRUE))
  }, error = function(e) {
    cat("Could not read the map's details:", conditionMessage(e), "\n")
    character()
  })
  unique(c(parent, map_id))
}

as_text <- function(layer) {
  names(layer)[names(layer) == attr(layer, "sf_column")] <- "geometry"
  st_geometry(layer) <- "geometry"
  fields <- setdiff(names(layer), "geometry")
  layer[fields] <- lapply(st_drop_geometry(layer)[fields], as.character)
  layer
}

read_page <- function(path) {
  start <- paste(readLines(path, n = 3, warn = FALSE), collapse = " ")
  if (!grepl("FeatureCollection", start)) {
    stop("portal replied: ", substr(start, 1, 200), call. = FALSE)
  }
  if (grepl('"features"\\s*:\\s*\\[\\s*\\]', start)) return(NULL)
  as_text(suppressWarnings(st_read(path, quiet = TRUE)))
}

bind_pages <- function(pages) {
  fields <- unique(unlist(lapply(pages, names)))
  do.call(rbind, lapply(pages, function(page) {
    for (f in setdiff(fields, names(page))) page[[f]] <- NA_character_
    page[fields]
  }))
}

download_pages <- function(id) {
  pages <- list()
  offset <- 0
  repeat {
    url <- paste0(
      portal, "/resource/", id, ".geojson?%24order=%3Aid&%24limit=", page_size,
      "&%24offset=", format(offset, scientific = FALSE)
    )
    page <- NULL
    for (i in 1:3) {
      page <- tryCatch(list(read_page(fetch(url, ".geojson"))), error = identity)
      if (!inherits(page, "error")) break
      Sys.sleep(i)
    }
    if (inherits(page, "error")) stop(conditionMessage(page), call. = FALSE)
    page <- page[[1]]
    if (is.null(page)) break
    pages[[length(pages) + 1]] <- page
    offset <- offset + page_size
    cat("  downloaded", sum(vapply(pages, nrow, integer(1))), "rows\n")
    if (nrow(page) < page_size) break
  }
  if (length(pages) == 0) stop("no rows returned", call. = FALSE)
  bind_pages(pages)
}

download_circuits <- function() {
  for (id in find_ids()) {
    cat("Trying dataset", id, "\n")
    layer <- tryCatch(download_pages(id), error = function(e) {
      cat("  failed:", conditionMessage(e), "\n")
      NULL
    })
    if (!is.null(layer) && !all(st_is_empty(layer))) return(layer)
  }
  stop("Download failed. See the Manual note at the top of this file.", call. = FALSE)
}

read_csv_export <- function(path) {
  rows <- read.csv(path, colClasses = "character", check.names = FALSE)
  is_wkt <- vapply(rows, function(x) any(grepl("^\\s*(MULTI)?LINESTRING", x)), logical(1))
  if (!any(is_wkt)) stop("No line geometry column found in ", path, call. = FALSE)
  shape <- names(rows)[is_wkt][1]
  rows[[shape]][!nzchar(rows[[shape]])] <- "MULTILINESTRING EMPTY"
  as_text(st_as_sf(rows, wkt = shape, crs = 4326))
}

if (file.exists(raw_path)) {
  circuits <- st_read(raw_path, quiet = TRUE)
} else {
  circuits <- if (file.exists(csv_path)) read_csv_export(csv_path) else download_circuits()
  st_write(circuits, raw_path, quiet = TRUE)
}

cat("\nRows:          ", nrow(circuits), "\n")
cat("File size (MB):", round(file.size(raw_path) / 1024^2, 1), "\n")
cat("CRS:           ", st_crs(circuits)$input, "\n")
cat("Empty shapes:  ", sum(st_is_empty(circuits)), "\n")
cat("Bounding box:\n")
print(st_bbox(circuits))
cat("Geometry types:\n")
print(table(as.character(st_geometry_type(circuits)), dnn = NULL))
cat("Columns:\n")
str(st_drop_geometry(circuits))

preview <- ggplot(circuits[!st_is_empty(circuits), ]) +
  geom_sf(colour = "#00F5D4", linewidth = 0.1, alpha = 0.6) +
  theme_void() +
  theme(plot.background = element_rect(fill = "#0B0F17", colour = NA))

ggsave(preview_path, preview, width = 10, height = 10, dpi = 200)
cat("Preview saved to", preview_path, "\n")