# Writes one page per school of the CSV named on the command line (school_number, school_name) into schools/ (a front matter and the shared
# _school.qmd), one per board of those schools into boards/ (with _board.qmd), and _selector.rds, what the selector pages (index.qmd and
# the boards' pages) read: the schools, the boards and their outlines (R/boards.R). Each school's page ends with its board's section, a
# fragment written once per board into board_sections/ (R/board_section.R). The data is OnSchools's latest downloaded release
# (OnSchools::onschools_download()).
# Rscript make_pages.R sample_schools.csv
suppressPackageStartupMessages(library(tidyverse))
source("R/setup.R")
source("R/boards.R")
source("R/board_section.R")

schools_csv <- commandArgs(trailingOnly = TRUE)[1]
schools <- read_csv(schools_csv, col_types = cols(.default = "c"))
for (folder in c("schools", "boards", "board_sections")) {
  dir.create(folder, showWarnings = FALSE)
  unlink(list.files(folder, "\\.q?md$", full.names = TRUE))
}
# The name as the Ministry writes it: every ASCII punctuation mark escaped, so Pandoc's smart punctuation leaves "St." and "'" alone,
# in a single-quoted YAML string (a quote doubled).
yaml_title <- function(name) {
  markdown <- str_replace_all(name, "([!-/:-@\\[-`{-~])", "\\\\\\1")
  str_c("'", str_replace_all(markdown, "'", "''"), "'")
}
front_matter <- function(name, params) {
  c(
    "---",
    str_c("title: ", yaml_title(name)),
    str_c("header: ", yaml_title(str_c("Ontario Schools: ", name))),
    "params:",
    params,
    "  root: \"..\"",
    "---"
  )
}
page <- function(number, name, board) {
  c(
    front_matter(
      name,
      str_c("  school: \"", number, "\"")
    ),
    "",
    "{{< include ../_school.qmd >}}",
    if (!is.na(board)) {
      c("", str_c("{{< include ../board_sections/_", board, ".md >}}"))
    },
    "",
    "{{< include ../_sources.qmd >}}"
  )
}
con <- OnSchools::onschools_connect()
selector <- selector_data(con, schools)
about_boards <- board_data(con)
board_of <- tbl(con, "school_directory") |>
  select(school_number, board_number, school_name) |>
  collect()
DBI::dbDisconnect(con, shutdown = TRUE)
write_rds(selector, "_selector.rds")
in_directory <- match(schools$school_number, board_of$school_number)
boards <- board_of$board_number[in_directory]
# the title is the directory's name (the data build fixed its known errors), or the list's name where the directory has no row
titles <- coalesce(board_of$school_name[in_directory], schools$school_name)
pwalk(
  list(schools$school_number, titles, boards),
  \(n, name, board) {
    write_lines(page(n, name, board), file.path("schools", str_c(n, ".qmd")))
  }
)
walk(unique(na.omit(boards)), \(b) {
  write_lines(
    board_section(about_boards, b),
    file.path("board_sections", str_c("_", b, ".md"))
  )
})
board_page <- function(number, name) {
  c(
    front_matter(name, str_c("  board: \"", number, "\"")),
    "",
    "{{< include ../_board.qmd >}}",
    "",
    "{{< include ../_sources.qmd >}}"
  )
}
walk2(selector$boards$board_number, selector$boards$board_name, \(n, name) {
  write_lines(board_page(n, name), file.path("boards", str_c(n, ".qmd")))
})
cat(
  nrow(schools),
  "school pages and",
  nrow(selector$boards),
  "board pages written\n"
)
