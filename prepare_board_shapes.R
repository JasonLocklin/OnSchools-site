# The boards' areas for the maps (board_shapes.geojson): the Ministry's school board boundaries, the four systems' shapefiles of
# Ontario GeoHub (https://geohub.lio.gov.on.ca/datasets/601abb68588c4a258c23a12c911f18f9, Open Government Licence – Ontario),
# simplified to about 100 metres, with each board's head office (place and city: the maps put its pin there).
# Run when the shapefiles are downloaded again:
# Rscript prepare_board_shapes.R [<SchoolBoardBoundaries.zip>]
suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
})
source("R/setup.R")
zip <- coalesce(
  commandArgs(trailingOnly = TRUE)[1],
  "SchoolBoardBoundaries.zip"
)

folder <- tempfile("boards")
unzip(zip, exdir = folder)
shapes <- list.files(folder, "\\.shp$", recursive = TRUE, full.names = TRUE) |>
  map(\(f) {
    st_read(f, quiet = TRUE) |>
      transmute(
        board_number = BOARD_NUM,
        system = str_c(str_to_lower(LANGUAGE), "_", str_to_lower(TYPE)),
        office_lon = X_COORD,
        office_lat = Y_COORD,
        office_city = CITY
      ) |>
      st_transform(3347)
  }) |>
  list_rbind() |>
  st_as_sf() |>
  st_make_valid() |>
  st_simplify(dTolerance = 100) |>
  st_make_valid() |>
  st_collection_extract("POLYGON")
# islands under a square kilometre go: invisible at a board's scale, and most of the file's size
shapes <- shapes |>
  st_cast("POLYGON", warn = FALSE) |>
  filter(as.numeric(st_area(geometry)) > 1e6) |>
  group_by(board_number, system, office_lon, office_lat, office_city) |>
  summarise(.groups = "drop") |>
  st_collection_extract("POLYGON") |>
  st_transform(4326)
# the source cuts city names at 14 characters, and misspells St. Catharines
shapes <- shapes |>
  mutate(
    office_city = replace_values(
      office_city,
      c("Sault Ste Mari", "Sault Ste. Mar") ~ "Sault Ste. Marie",
      "St. Catherines" ~ "St. Catharines"
    )
  )
stopifnot(!anyDuplicated(shapes$board_number))
st_write(
  shapes,
  "board_shapes.geojson",
  delete_dsn = TRUE,
  quiet = TRUE,
  layer_options = "COORDINATE_PRECISION=5"
)
cat(nrow(shapes), "boards\n")
