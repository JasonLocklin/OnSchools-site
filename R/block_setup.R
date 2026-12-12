# What every script of blocks/ shares, beside R/setup.R: the helpers that write a block's text, show_figure() and build_blocks().
#
# A school page is made of blocks: the output of one chunk of _school.qmd. Each script in blocks/ makes the blocks of one part of
# the page, for many schools, into objects/<school number>/<block>.rds (or SCHOOL_SITE_OBJECTS); the page only puts each block back
# (R/show_block.R). A script sources this file, loads what its own blocks need, defines one function per block,
# function(number, con, years), that prints the block (cat(), show_figure()), and ends with build_blocks(). It takes
# the schools on the command line:
#   Rscript blocks/results.R pages          every school page that make_pages.R wrote
#   Rscript blocks/results.R sample         the schools of sample_schools.csv
#   Rscript blocks/results.R 771686         one school, or the path of a CSV with a school_number column
# Without them (RStudio's Source button), it builds the example school below; `just page 771686` then shows its page.

source("R/setup.R")

# A secondary school with every part of the page (map, enrolment, demographics, Grades 9 and 10, questionnaire).
# For an elementary school with every part of the page (Grades 3 and 6), use 016796.
EXAMPLE_SCHOOL <- "771686"

# ---- the text of a block

pct <- function(x) if_else(is.na(x), NA_character_, str_c(round(x), "%"))

# A share as the tables write it, and the change between two.
share <- function(x) if_else(is.na(x), "–", str_c(x, "%"))

change <- function(now, before) {
  if_else(
    is.na(now) | is.na(before),
    "–",
    str_replace(sprintf("%+d", as.integer(now - before)), "^\\+0$", "0")
  )
}

# What has no value for the school, in one sentence (nothing when everything has).
not_reported <- function(labels) {
  if (length(labels)) {
    str_c("Not reported for this school: ", str_c(labels, collapse = "; "), ".")
  } else {
    ""
  }
}

# Where and when the data of a figure or table is from, in small grey under it: `name` (a link to the sources at the end) and `date`.
source_note <- function(name, date = "") {
  cat(
    "\n\n<p class=\"source\">Source: <a href=\"#using-this-data\">",
    name,
    "</a>",
    if (nzchar(date)) ", ",
    date,
    "</p>\n\n",
    sep = ""
  )
}

# The first and the last of some school years, written short.
year_range <- function(years) {
  ends <- short_year(range(years))
  if (ends[1] == ends[2]) ends[1] else str_c(ends[1], " to ", ends[2])
}

eqao_note <- function(years, what = "EQAO open data") {
  source_note(what, str_c(year_range(years), " (retrieved ", source_dates$eqao_retrieved, ")"))
}

# ---- building the blocks

# The figures of the block being built.
recording <- new.env()

# A figure of the block: drawn as SVG text with its alt text (labs(alt) as given: get_alt_text() would build the plot a second time),
# and "<<figure:n>>" in the block's text where it goes; the page writes the SVG file (R/show_block.R). `cell`: in an output cell of
# its own, centred, as a figure inside other content.
show_figure <- function(plot, width, height, bg = "white", cell = FALSE) {
  svg <- svglite::svgstring(width = width, height = round(height, 2), bg = bg, standalone = TRUE)
  print(plot)
  dev.off()
  figure <- list(svg = as.character(svg()), alt = plot@labels$alt %||% "", cell = cell)
  recording$figures <- c(recording$figures, list(figure))
  cat("\n\n<<figure:", length(recording$figures), ">>\n\n", sep = "")
}
# A figure inside a section of other content, on a transparent background.
show_sized <- function(plot, height, width = 5) show_figure(plot, width, height, bg = "transparent", cell = TRUE)

block_schools <- function(which) {
  if (is.na(which)) {
    EXAMPLE_SCHOOL
  } else if (which == "pages") {
    str_remove(list.files("schools", "\\.qmd$"), "\\.qmd$")
  } else if (str_detect(which, "^[0-9]+$")) {
    which
  } else {
    read.csv(if (which == "sample") "sample_schools.csv" else which, colClasses = "character")$school_number
  }
}

# Builds each block (a named list of functions) for each school the command line names. A block is list(text, figures): what its
# function prints, the tables' HTML as raw blocks (which Quarto 1 and 2 both pass through), and its figures.
build_blocks <- function(blocks) {
  schools <- block_schools(commandArgs(trailingOnly = TRUE)[1])
  objects <- Sys.getenv("SCHOOL_SITE_OBJECTS", "objects")
  # gt and knitr write the tables as in an HTML page
  knitr::opts_knit$set(rmarkdown.pandoc.to = "html")
  con <- OnSchools::onschools_connect()
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE))
  years <- data_years(con)
  started <- Sys.time()
  for (number in schools) {
    dir.create(file.path(objects, number), recursive = TRUE, showWarnings = FALSE)
    for (name in names(blocks)) {
      recording$figures <- list()
      text <- tryCatch(
        capture.output(invisible(blocks[[name]](number, con, years))),
        error = \(e) stop("school ", number, ", block ", name, ": ", conditionMessage(e), call. = FALSE)
      )
      text <- str_c(text, collapse = "\n") |>
        str_replace_all(regex("<!--html_preserve-->(.*?)<!--/html_preserve-->", dotall = TRUE), "\n```{=html}\n\\1\n```\n")
      # written whole or not at all: a stopped build leaves no half file
      path <- file.path(objects, number, str_c(name, ".rds"))
      saveRDS(list(text = text, figures = recording$figures), str_c(path, ".part"))
      file.rename(str_c(path, ".part"), path)
    }
  }
  message(
    str_c(names(blocks), collapse = ", "), ": ", length(schools), " school(s) in ", objects, ", ",
    round(as.numeric(Sys.time() - started, units = "secs")), " s"
  )
}
