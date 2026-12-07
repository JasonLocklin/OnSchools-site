# The selector maps' base map: our own vector tiles of OpenStreetMap, drawn by MapLibre through R's mapgl. The tiles are Protomaps' daily
# build, cut to Ontario as one PMTiles file that the web server serves at tiles_url. The style follows Protomaps' minimal "white" flavour
# (its layers and filters, @protomaps/basemaps 5.7.2), with the roads a shade darker. It has no labels, so there are no fonts to host.
# Its JavaScript is mapgl's own.

tiles_url <- "/tiles/ontario.pmtiles"
# The tiles' extent (`pmtiles show`: Ontario's bounding box) and a degree around it: the maps cannot be moved past it.
max_bounds <- list(c(-96.2, 40.6), c(-73.3, 57.9))

# Colours (_brand.yml): Protomaps' white flavour, the water tinted toward the site's blues.
base_colours <- brand_colours(c(
  earth = "map-earth",
  water = "map-water",
  park = "map-park",
  highway = "map-highway",
  major = "map-major",
  minor = "map-minor",
  boundary = "map-boundary"
))

# A road's width by zoom (MapLibre's exponential interpolation), from the flavour's stops.
widths <- function(...) {
  c(list("interpolate", list("exponential", 1.6), list("zoom")), list(...))
}

road_layer <- function(map, id, kind, colour, width, extra = list()) {
  mapgl::add_line_layer(
    map,
    id = id,
    source = "osm",
    source_layer = "roads",
    filter = c(
      list("all", list("!has", "is_tunnel"), list("==", "kind", kind)),
      extra
    ),
    line_color = colour,
    line_width = width,
    line_cap = "round",
    line_join = "round"
  )
}

# An empty map on the base layers. `bounds` is an sf object to fit.
basemap <- function(bounds, height) {
  style <- list(
    version = 8,
    sources = setNames(list(), character()),
    layers = list(list(
      id = "background",
      type = "background",
      paint = list(`background-color` = base_colours[["earth"]])
    ))
  )
  mapgl::maplibre(
    style = style,
    bounds = bounds,
    height = height,
    projection = "mercator",
    maxBounds = max_bounds,
    # a board with one school opens on its town, not on a blank map
    fitBoundsOptions = list(maxZoom = 11)
  ) |>
    mapgl::add_pmtiles_source(id = "osm", url = tiles_url) |>
    mapgl::add_fill_layer(
      id = "earth",
      source = "osm",
      source_layer = "earth",
      fill_color = base_colours[["earth"]]
    ) |>
    mapgl::add_fill_layer(
      id = "parks",
      source = "osm",
      source_layer = "landuse",
      filter = list(
        "in",
        "kind",
        "park",
        "national_park",
        "nature_reserve",
        "protected_area",
        "forest",
        "wood",
        "golf_course",
        "cemetery"
      ),
      fill_color = base_colours[["park"]],
      fill_opacity = list(
        "interpolate",
        list("linear"),
        list("zoom"),
        6,
        0,
        11,
        1
      )
    ) |>
    mapgl::add_fill_layer(
      id = "water",
      source = "osm",
      source_layer = "water",
      # areas only: a river is a line, and filling it draws a lake that is not there
      filter = list("==", list("geometry-type"), "Polygon"),
      fill_color = base_colours[["water"]]
    ) |>
    road_layer(
      "minor",
      "minor_road",
      base_colours[["minor"]],
      widths(11, 0, 12.5, 0.5, 15, 2, 18, 11),
      list(list("!=", "kind_detail", "service"))
    ) |>
    road_layer(
      "major",
      "major_road",
      base_colours[["major"]],
      widths(6, 0, 12, 1.6, 15, 3, 18, 13)
    ) |>
    road_layer(
      "highway",
      "highway",
      base_colours[["highway"]],
      widths(3, 0, 6, 1.1, 12, 1.6, 15, 5, 18, 15)
    ) |>
    mapgl::add_line_layer(
      id = "boundaries",
      source = "osm",
      source_layer = "boundaries",
      filter = list("<=", "kind_detail", 4),
      line_color = base_colours[["boundary"]],
      line_width = 0.6,
      line_dasharray = c(3, 2)
    )
}
