# Puts a block made in advance (R/block_setup.R) back in a school page: its Markdown, and each figure's SVG written where knitr would have
# written it, with its alt text. Base R and knitr only: the page loads no other package and does not connect to the data.

read_block <- function(name) {
  folder <- Sys.getenv("SCHOOL_SITE_OBJECTS")
  if (!nzchar(folder)) folder <- file.path(params$root, "objects")
  path <- file.path(folder, params$school, paste0(name, ".rds"))
  if (!file.exists(path)) {
    stop(
      "no block ", name, " for school ", params$school, " in ", folder, ": run `just build-objects` (its script in blocks/)",
      call. = FALSE
    )
  }
  readRDS(path)
}

show_block <- function(name) {
  block <- read_block(name)
  if (!nzchar(block$text)) return(invisible())
  numbers <- as.integer(regmatches(block$text, gregexpr("(?<=<<figure:)\\d+(?=>>)", block$text, perl = TRUE))[[1]])
  pieces <- strsplit(block$text, "<<figure:\\d+>>")[[1]]
  out <- pieces[1]
  for (i in seq_along(numbers)) {
    figure <- block$figures[[numbers[i]]]
    path <- knitr::fig_path(".svg", number = i)
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    writeLines(figure$svg, path)
    alt <- gsub('"', '\\\\"', figure$alt)
    image <- sprintf('![](%s){fig-alt="%s"}', path, alt)
    if (figure$cell) image <- paste0("::: {.cell}\n\n::: {.cell-output-display}\n\n", image, "\n\n:::\n\n:::")
    out <- c(out, image, if (i < length(pieces)) pieces[i + 1])
  }
  cat(out, sep = "")
}
