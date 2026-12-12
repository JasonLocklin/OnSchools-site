# Technology and language at home: EQAO's questionnaire, the latest year, each answer's share of the respondents.
# Blocks: home. Rscript blocks/home.R (README.md, Building)

source("R/block_setup.R")
source("R/figures.R")
source("R/questionnaire.R")

# ---- the blocks

home_block <- function(number, con, years) {
  home <- home_of(con, number, years$questionnaire) |> rename(category = response)
  home_titles <- c(access = "Technology at home", home_language = "Language at home", first_language = "First language")
  for (h in intersect(names(home_titles), home$theme)) {
    rows <- filter(home, theme == h) |> arrange(indicator)
    reading <- if (any(rows$assessment %in% c("G3", "G6"))) "The students who wrote the reading test.\n\n"
    cat("\n### ", home_titles[[h]], "\n\n", reading, sep = "")
    show_wide(answers_figure(rows, home_answers[[h]], blues(home_answers[[h]], rows$category)), answers_height(rows, fixed = 1.7))
    eqao_note(years$questionnaire, "EQAO open data, student questionnaire")
  }
}

build_blocks(list(
  `home` = home_block
))
