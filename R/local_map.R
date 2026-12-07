# The small map of a school's surroundings at the top of its page: roads, water and parks within about 1 km, the main and secondary streets
# named, the school a dot (ggplot2, drawn as SVG like the other figures). Map data: OpenStreetMap (ODbL), Geofabrik's Ontario extract,
# reduced once by prepare_osm.R to the layers below (`osm_gpkg`).

suppressPackageStartupMessages({
  library(sf)
  library(ggplot2)
})

road_classes <- c(
  motorway = "major",
  trunk = "major",
  primary = "major",
  secondary = "major",
  motorway_link = "major",
  trunk_link = "major",
  primary_link = "major",
  secondary_link = "major",
  tertiary = "minor",
  tertiary_link = "minor",
  residential = "local",
  unclassified = "local",
  living_street = "local"
)
road_look <- tibble(
  class = c("local", "minor", "major"),
  colour = brand_colours(c("street-local", "street-minor", "street-major")),
  width = c(0.35, 0.7, 1.3)
)

# The square of `half` metres around a point, in Statistics Canada's Lambert projection (metres).
square_around <- function(lon, lat, half) {
  centre <- st_sfc(st_point(c(lon, lat)), crs = 4326) |> st_transform(3347)
  st_buffer(centre, half, endCapStyle = "SQUARE")
}

# One layer of the GeoPackage inside the square, clipped to it.
layer_in <- function(gpkg, layer, square) {
  box <- st_as_text(st_geometry(st_transform(square, 4326))[[1]])
  found <- st_read(gpkg, layer = layer, wkt_filter = box, quiet = TRUE)
  # GDAL names the GeoPackage's geometry column `geom`, and the code names it `geometry`
  st_geometry(found) <- "geometry"
  found |>
    st_transform(3347) |>
    st_intersection(square) |>
    suppressWarnings()
}

# Where to write the names of the main and secondary streets: each street's pieces joined, on its longest stretch in the square, along
# the street, clear of the school's dot (`centre`) and of the names placed before; at most `n`, the longest streets first.
road_labels <- function(roads, centre, box, n = 6) {
  streets <- roads |>
    filter(class %in% c("major", "minor"), !is.na(name)) |>
    # a street clipped at the square's edge can leave a point: lines only
    filter(st_is(geometry, c("LINESTRING", "MULTILINESTRING"))) |>
    summarise(
      geometry = st_line_merge(st_cast(st_union(geometry), "MULTILINESTRING")),
      .by = name
    ) |>
    st_cast("MULTILINESTRING") |>
    st_cast("LINESTRING") |>
    suppressWarnings() |>
    mutate(length = as.numeric(st_length(geometry))) |>
    slice_max(length, n = 1, by = name, with_ties = FALSE) |>
    filter(length > 250) |>
    slice_max(length, n = n, with_ties = FALSE)
  placed <- tibble(name = character(), x = numeric(), y = numeric(), angle = numeric())
  for (i in seq_len(nrow(streets))) {
    placed <- bind_rows(placed, label_spot(streets$name[i], st_geometry(streets)[i], centre, placed, box))
  }
  placed
}

# A name's place on its street: the first point, from the middle outwards (to a fifth from either end), that meets three conditions:
# - clear of the school by half the name's length and 60 m (about 10 m a letter where an inch is about 310 m)
# - 250 m or more from the names placed before
# - wholly on the map.
# If no point meets them, the name has no place. The name is turned to follow the street, never upside down.
label_spot <- function(name, line, centre, placed, box) {
  at <- c(0.5, 0.4, 0.6, 0.3, 0.7, 0.2, 0.8)
  half_name <- 10 * nchar(name)
  for (k in at) {
    spot <- st_coordinates(st_line_sample(line, sample = k))[1, 1:2]
    ends <- st_coordinates(st_line_sample(line, sample = k + c(-0.05, 0.05)))
    angle <- atan2(diff(ends[, 2]), diff(ends[, 1]))
    reach <- abs(half_name * c(cos(angle), sin(angle))) + 15
    from <- \(x, y) sqrt((x - spot[1])^2 + (y - spot[2])^2)
    inside <- spot[1] - reach[1] > box[["xmin"]] && spot[1] + reach[1] < box[["xmax"]] &&
      spot[2] - reach[2] > box[["ymin"]] && spot[2] + reach[2] < box[["ymax"]]
    if (inside && from(centre[1], centre[2]) >= 60 + half_name && all(from(placed$x, placed$y) >= 250)) {
      degrees <- angle * 180 / pi
      return(tibble(
        name = name,
        x = spot[[1]],
        y = spot[[2]],
        angle = if_else(degrees > 90, degrees - 180, if_else(degrees < -90, degrees + 180, degrees))
      ))
    }
  }
  NULL
}

# `across` metres wide, `ratio` the height to the width; drawn so that an inch is about 310 m (label_spot()'s letters).
local_map <- function(gpkg, lon, lat, across = 2000, ratio = 2.5 / 6.4) {
  half <- across / 2
  square <- square_around(lon, lat, half)
  # the square's middle band
  band <- st_bbox(square)
  middle <- (band[["ymin"]] + band[["ymax"]]) / 2
  band[c("ymin", "ymax")] <- middle + c(-1, 1) * half * ratio
  square <- st_as_sfc(band)
  roads <- layer_in(gpkg, "roads", square) |>
    mutate(class = road_classes[highway]) |>
    left_join(road_look, by = "class") |>
    mutate(class = factor(class, road_look$class)) |>
    arrange(class)
  water <- layer_in(gpkg, "water", square)
  parks <- layer_in(gpkg, "parks", square)
  school <- st_sfc(st_point(c(lon, lat)), crs = 4326) |> st_transform(3347)
  box <- st_bbox(square)
  named <- unique(na.omit(roads$name[roads$class == "major"]))
  alt <- str_c(
    "Map of the streets, water and parks around the school, which is at the centre (about ", across / 1000, " kilometres across)",
    if (length(named)) {
      str_c("; main roads: ", str_c(head(named, 6), collapse = ", "))
    } else {
      ""
    },
    "."
  )
  ggplot() +
    geom_sf(data = parks, fill = brand_colour("street-park"), colour = NA) +
    geom_sf(data = water, fill = brand_colour("street-water"), colour = NA) +
    geom_sf(
      data = roads,
      aes(colour = colour, linewidth = width),
      lineend = "round"
    ) +
    geom_label(
      data = road_labels(roads, st_coordinates(school), box),
      aes(x, y, label = name, angle = angle),
      size = 3,
      colour = brand_colour("street-label"),
      fill = alpha(brand_colour("paper"), 0.85),
      border.colour = NA,
      label.padding = unit(0.08, "lines")
    ) +
    geom_sf(
      data = school,
      shape = 21,
      size = 4.5,
      fill = brand_colour("school"),
      colour = brand_colour("paper"),
      stroke = 1.2
    ) +
    scale_colour_identity() +
    scale_linewidth_identity() +
    coord_sf(
      xlim = box[c("xmin", "xmax")],
      ylim = box[c("ymin", "ymax")],
      expand = FALSE,
      datum = NA
    ) +
    labs(alt = alt) +
    theme_void() +
    theme(panel.border = element_rect(fill = NA, colour = brand_colour("street-border")))
}
