# Who wrote each EQAO test, beside the province, the board in the table only (EQAO's open data).
# Blocks: profile. Rscript blocks/profile.R (README.md, Building)

source("R/block_setup.R")
source("R/figures.R")
suppressPackageStartupMessages(library(gt))

# Who wrote each EQAO test in `year` (EQAO's open data, the suppressed release): one row per grade and characteristic, the province's share
# beside the school's.
profile_labels <- c(
  english_language_learner = "English language learners",
  french_language_learner = "French language learners",
  special_education_needs = "Students with special education needs (not gifted)",
  first_language = "First language English (or French in a French school)"
)

profile_of <- function(con, number, year) {
  tbl(con, "profile") |>
    filter(
      org_level == "school",
      school_number == !!number,
      school_year == !!year,
      # Grades 3 and 6: the students of the reading test, as the questionnaire's
      !assessment %in% c("G3", "G6") | subject == "reading",
      category %in% c("yes", "english_or_french")
    ) |>
    grade_10_first_time() |>
    select(
      school_year,
      assessment,
      characteristic,
      category,
      school = percent,
      reason = percent_na_reason,
      board = board_percent,
      ontario = province_percent
    ) |>
    collect() |>
    mutate(label = profile_labels[characteristic]) |>
    filter(
      !is.na(label),
      reason != "not_applicable",
      !(reason == "no_data" & is.na(ontario))
    ) |>
    mutate(
      label = factor(label, rev(profile_labels)),
      assessment = factor(assessment, names(assessments))
    )
}

# ---- the blocks

profile_block <- function(number, con, years) {
  tested <- profile_of(con, number, years$profile)
  if (nrow(tested)) {
    cat("\n### Who wrote EQAO's tests, ", short_year(tested$school_year[1]),
        "\n\nThe students who wrote each grade's tests, with the board's and the province's shares for reference. ",
        "Grades 3 and 6: the students of the reading test.\n\n", sep = "")
    for (a in levels(droplevels(tested$assessment))) {
      rows <- filter(tested, assessment == a, !is.na(school)) |> mutate(label = fct_drop(label))
      cat("\n#### ", assessments[[a]], "\n\n", sep = "")
      if (nrow(rows)) {
        cat(":::: {layout=\"[48,52]\"}\n\n")
        show_sized(demographics_figure(rows), rows_height(nrow(rows), fixed = 1.4, per_row = 0.65))
        cat("\n\n")
        table <- rows |>
          arrange(desc(label)) |>
          transmute(`Share of students` = as.character(label), School = share(school), Board = share(board), Province = share(ontario)) |>
          gt() |>
          cols_align("center", -`Share of students`)
        cat(knitr::knit_print(table))
        cat("\n\n::::\n\n")
      }
      cat(not_reported(as.character(filter(tested, assessment == a, is.na(school))$label)), "\n\n")
    }
    eqao_note(tested$school_year)
  }
}

build_blocks(list(
  `profile` = profile_block
))
