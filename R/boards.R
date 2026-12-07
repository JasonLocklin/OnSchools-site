# The school selector: the boards on a map of Ontario, then a board's schools on a map of the board (mapgl on our own OpenStreetMap
# tiles, R/basemap.R; the JavaScript is the R package's own). The boards' areas are their boundaries, and boards of different systems
# overlap. A board's pin is its head office (the middle of its schools for a board without one in the Ministry's file). Pins closer than a
# few kilometres are spread on a small ring so that each can be clicked.

# sf is loaded so that dplyr's verbs keep the outlines' geometry.
suppressPackageStartupMessages(library(sf))

systems <- c(
  english_public = "English Public",
  english_catholic = "English Catholic",
  french_public = "French Public",
  french_catholic = "French Catholic",
  authority = "School Authorities"
)
# Two calm families: blue for the public boards, green for the Catholic ones (they cover the same places, and blue and green stay apart
# in every common colour vision); English darker, French lighter. Each is 3:1 or more on the tiles.
system_colours <- brand_colours(c(
  english_public = "english-public",
  english_catholic = "english-catholic",
  french_public = "french-public",
  french_catholic = "french-catholic",
  authority = "authority"
))

# A school's system (its language and type in the Ministry's workbook); hospital, provincial and separate schools of one board are
# authorities.
system_of <- function(language, type) {
  system <- str_c(str_to_lower(language), "_", str_to_lower(type))
  if_else(system %in% names(systems), system, "authority")
}

# A board's one system (a board with a hospital or provincial school among others keeps the others').
sort_systems <- function(x) names(systems)[min(match(x, names(systems)))]

# The boards' boundaries (Ontario GeoHub, prepare_board_shapes.R).
board_shapes <- function() sf::st_read("board_shapes.geojson", quiet = TRUE)

# Their source, for "Using this data" on the pages with a board map (markdown: a heading and the APA entry).
board_boundaries_source <- str_c(
  "**Board boundaries**\n\n",
  "Ontario Ministry of Education. (2023). *School board boundaries* \\[Data set\\]. Ontario GeoHub.\n",
  "<https://geohub.lio.gov.on.ca/datasets/601abb68588c4a258c23a12c911f18f9>"
)

# Points closer than `metres` to another are moved onto a ring of that radius around their group's centre, in the order given.
spread <- function(points, metres) {
  # a point without a place (a school authority whose schools have no coordinates) is kept, unspread: it is listed, not mapped
  unplaced <- filter(points, is.na(lon) | is.na(lat))
  points <- filter(points, !is.na(lon), !is.na(lat))
  # a single point has nothing to be spread from (and hclust() needs two)
  if (nrow(points) < 2) {
    return(bind_rows(points, unplaced))
  }
  projected <- sf::st_as_sf(
    points,
    coords = c("lon", "lat"),
    crs = 4326,
    remove = FALSE
  ) |>
    sf::st_transform(3347)
  xy <- sf::st_coordinates(projected)
  group <- cutree(hclust(dist(xy), method = "single"), h = metres)
  points |>
    mutate(x = xy[, 1], y = xy[, 2], group = group) |>
    mutate(
      n = n(),
      angle = 2 * pi * (row_number() - 1) / n,
      x = if_else(n > 1, mean(x) + metres * cos(angle), x),
      y = if_else(n > 1, mean(y) + metres * sin(angle), y),
      .by = group
    ) |>
    sf::st_as_sf(coords = c("x", "y"), crs = 3347) |>
    sf::st_transform(4326) |>
    mutate(
      lon = sf::st_coordinates(geometry)[, 1],
      lat = sf::st_coordinates(geometry)[, 2]
    ) |>
    sf::st_drop_geometry() |>
    select(-group, -n, -angle) |>
    bind_rows(unplaced)
}

# What the selector pages read (make_pages.R calls it): the built schools with their board and place, the boards with a pin, and
# the areas of those boards.
selector_data <- function(con, schools) {
  directory <- tbl(con, "school_directory") |>
    filter(school_number %in% !!schools$school_number) |>
    select(
      school_number,
      school_name,
      school_level,
      school_language,
      school_type,
      board_number,
      board_name,
      latitude,
      longitude
    ) |>
    collect() |>
    # the level is shown on the pages, in words
    mutate(school_level = words(school_level))
  outlines <- board_shapes() |>
    filter(board_number %in% directory$board_number)
  offices <- outlines |>
    sf::st_drop_geometry() |>
    select(board_number, office_lon, office_lat, office_city)
  boards <- directory |>
    summarise(
      board_name = first(board_name),
      schools = n(),
      lon = mean(longitude, na.rm = TRUE),
      lat = mean(latitude, na.rm = TRUE),
      system = system_of(school_language, school_type) |> sort_systems(),
      .by = board_number
    ) |>
    # the pin is the head office, and a board with no boundary in the Ministry's file keeps the middle of its schools
    left_join(offices, by = join_by(board_number)) |>
    mutate(lon = coalesce(office_lon, lon), lat = coalesce(office_lat, lat)) |>
    select(board_number, board_name, system, schools, lon, lat, office_city) |>
    arrange(board_number) |>
    spread(metres = 6000)
  schools <- directory |>
    filter(!is.na(latitude)) |>
    rename(lon = longitude, lat = latitude) |>
    arrange(school_number) |>
    spread(metres = 120)
  list(boards = boards, outlines = outlines, schools = schools)
}

# The province: the boards' outlines, faint, and a pin per board whose popup links to the board's page.
province_map <- function(selector) {
  boards <- selector$boards |>
    mutate(
      colour = system_colours[system],
      popup = str_c(
        "<a href=\"boards/",
        board_number,
        ".html\"><b>",
        htmltools::htmlEscape(board_name),
        "</b></a><br>",
        systems[system],
        ", ",
        schools,
        if_else(schools == 1, " school", " schools"),
        if_else(
          is.na(office_city),
          "",
          str_c("<br>Head office: ", htmltools::htmlEscape(office_city))
        )
      )
    ) |>
    filter(!is.na(lon)) |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326)
  # outlines a little coarser at the province's scale (1 km: the page stays small)
  outlines <- selector$outlines |>
    st_transform(3347) |>
    st_simplify(dTolerance = 1000) |>
    st_transform(4326) |>
    mutate(colour = system_colours[system])
  shown <- intersect(names(systems), boards$system)
  basemap(boards, height = 520) |>
    mapgl::add_fill_layer(
      id = "outlines",
      source = outlines,
      fill_color = mapgl::get_column("colour"),
      fill_opacity = 0.04
    ) |>
    mapgl::add_line_layer(
      id = "outline_lines",
      source = outlines,
      line_color = mapgl::get_column("colour"),
      line_width = 1,
      line_opacity = 0.5
    ) |>
    mapgl::add_circle_layer(
      id = "boards",
      source = boards,
      circle_color = mapgl::get_column("colour"),
      circle_radius = 7,
      circle_stroke_color = brand_colour("paper"),
      circle_stroke_width = 1.5,
      popup = "popup",
      tooltip = "board_name"
    ) |>
    mapgl::add_legend(
      "School boards",
      values = unname(systems[shown]),
      colors = unname(system_colours[shown]),
      type = "categorical",
      circular_patches = TRUE,
      # over the empty southwest, on white, so it covers no pin
      position = "bottom-left",
      style = mapgl::legend_style(
        background_color = brand_colour("paper"),
        background_opacity = 1,
        text_color = brand_colour("ink"),
        title_color = brand_colour("ink")
      )
    ) |>
    mapgl::add_navigation_control() |>
    without_web_font()
}

# mapgl's legend imports a font from Google; the legend then uses the visitor's own fonts.
without_web_font <- function(map) {
  map$x$legend_css <- str_remove(map$x$legend_css, "@import[^;]*;")
  map
}

# One board: its outline and a pin per school whose popup links to the school's page.
board_map <- function(selector, board) {
  colour <- system_colours[[
    filter(selector$boards, board_number == !!board)$system
  ]]
  schools <- filter(selector$schools, board_number == !!board) |>
    mutate(
      popup = str_c(
        "<a href=\"../schools/",
        school_number,
        ".html\"><b>",
        htmltools::htmlEscape(school_name),
        "</b></a><br>",
        school_level
      )
    ) |>
    filter(!is.na(lon)) |>
    st_as_sf(coords = c("lon", "lat"), crs = 4326)
  outline <- filter(selector$outlines, board_number == !!board)
  map <- basemap(if (nrow(outline)) outline else schools, height = 480)
  if (nrow(outline)) {
    map <- map |>
      mapgl::add_fill_layer(
        id = "outline",
        source = outline,
        fill_color = colour,
        fill_opacity = 0.05
      ) |>
      mapgl::add_line_layer(
        id = "outline_line",
        source = outline,
        line_color = colour,
        line_width = 1.5,
        line_opacity = 0.6
      )
  }
  map |>
    mapgl::add_circle_layer(
      id = "schools",
      source = schools,
      circle_color = colour,
      circle_radius = 6,
      circle_stroke_color = brand_colour("paper"),
      circle_stroke_width = 1.5,
      popup = "popup",
      tooltip = "school_name"
    ) |>
    mapgl::add_navigation_control()
}

# Every school in one searchable table, "School name (Board)", each linked to its page, by name (DT, a real HTML table; its search box and
# its JavaScript are the package's own). The table finds a school; it never orders or colours schools by results.
school_search <- function(selector) {
  schools <- selector$schools |>
    arrange(school_name, board_name, .locale = "en") |>
    transmute(
      School = str_c(
        "<a href=\"schools/",
        school_number,
        ".html\">",
        htmltools::htmlEscape(school_name),
        "</a> (",
        htmltools::htmlEscape(board_name),
        ")"
      ),
      Level = school_level
    )
  DT::datatable(
    schools,
    escape = FALSE,
    rownames = FALSE,
    selection = "none",
    style = "bootstrap5",
    options = list(
      dom = "ftp",
      pageLength = 8,
      ordering = FALSE,
      pagingType = "simple",
      language = list(search = "Search by school or board name:")
    )
  )
}
