# The school's local map (R/local_map.R), drawn twice so that the streets' names are readable: for a wide page and, closer, for a phone.
# A school without coordinates, or a build without the OpenStreetMap layers (prepare_osm.R; SCHOOL_SITE_OSM), has no map.
# Blocks: local-map. Rscript blocks/map.R (README.md, Building)

source("R/block_setup.R")
source("R/local_map.R")

# ---- the blocks

osm_layers <- Sys.getenv("SCHOOL_SITE_OSM", "osm/ontario_layers.gpkg")

# One drawing, `across` metres wide, shown where Bootstrap's display classes `show` let it.
map_at <- function(school, show, across, width, height) {
  cat("\n\n::: {.local-map ", show, "}\n\n", sep = "")
  show_sized(local_map(osm_layers, school$longitude, school$latitude, across, height / width), height, width)
  cat("

<p class=\"source\">About ", across / 1000,
      " kilometres across. Map data © OpenStreetMap contributors (ODbL), ", source_dates$map_data, ".</p>

:::

", sep = "")
}

local_map_block <- function(number, con, years) {
  school <- school_info(con, number, years$enrolment)
  if (!is.na(school$latitude) && file.exists(osm_layers)) {
    map_at(school, ".d-none .d-lg-block", 2000, 6.4, 2.5)
    map_at(school, ".d-lg-none", 1200, 3.7, 3)
  }
}

build_blocks(list(
  `local-map` = local_map_block
))
