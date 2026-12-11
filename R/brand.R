# The site's colours by name, from _brand.yml at the top of the project (Quarto sets QUARTO_PROJECT_ROOT while it renders).
brand <- yaml::read_yaml(file.path(Sys.getenv("QUARTO_PROJECT_ROOT", "."), "_brand.yml"))$color

# One colour: a palette name ("school") or a semantic one ("foreground"), as a hex value.
brand_colour <- function(name) {
  value <- brand$palette[[name]] %||% brand[[name]]
  if (is.null(value)) stop("no colour named ", name, " in _brand.yml")
  brand$palette[[value]] %||% value
}
# Several, keeping their names: brand_colours(c(School = "school", Board = "board")).
brand_colours <- function(names) vapply(names, brand_colour, character(1))
