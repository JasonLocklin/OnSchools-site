# Reduces Geofabrik's Ontario extract of OpenStreetMap (an .osm.pbf, about 1 GB) to the three layers the schools' local maps draw, in one
# GeoPackage: roads (their `highway` type and name), water and parks. GDAL streams each layer from the extract into the GeoPackage, so
# little memory is needed. Run once per extract (a few minutes a layer). Rscript prepare_osm.R <ontario.osm.pbf> <out.gpkg>
suppressPackageStartupMessages(library(tidyverse))
source("R/setup.R")
source("R/local_map.R")

args <- commandArgs(trailingOnly = TRUE)
pbf <- args[1]
out <- args[2]
quoted <- \(x) str_c("'", x, "'", collapse = ", ")
layers <- list(
  roads = c(
    "-select",
    "highway,name",
    "-where",
    str_c("highway IN (", quoted(names(road_classes)), ")"),
    "lines"
  ),
  water = c(
    "-select",
    "natural",
    "-where",
    "natural = 'water'",
    "multipolygons"
  ),
  parks = c(
    "-select",
    "leisure",
    "-where",
    "leisure IN ('park', 'playground', 'pitch') OR landuse IN ('recreation_ground', 'grass')",
    "multipolygons"
  )
)
# written under a temporary name and renamed when complete, so a half-written file is never read as the layers
partial <- str_c(out, ".partial")
unlink(partial)
iwalk(layers, \(options, name) {
  sf::gdal_utils(
    "vectortranslate",
    pbf,
    partial,
    options = c(
      "-f",
      "GPKG",
      if (file.exists(partial)) "-update",
      "-nln",
      name,
      "-nlt",
      "PROMOTE_TO_MULTI",
      options
    )
  )
  cat(name, "written\n")
})
file.rename(partial, out)
