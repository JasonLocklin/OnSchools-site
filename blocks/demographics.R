# The shares of the school's students (the Ministry's workbook, the 2021 Census), beside the board's and the province's averages: a
# figure of the latest year, and a table of every year for quoting.
# Blocks: demographics, demographics-table. Rscript blocks/demographics.R (README.md, Building)

source("R/block_setup.R")
source("R/figures.R")
suppressPackageStartupMessages(library(gt))

demographic_labels <- c(
  low_income = "Children in lower-income households",
  parents_no_degree = "Parents without a certificate, diploma or degree",
  special_education_not_gifted = "Receive special education services (not gifted)",
  gifted = "Identified as gifted",
  first_language_not_english = "First language not English",
  newcomer_not_english = "New to Canada from a non-English-speaking country",
  first_language_not_french = "First language not French",
  newcomer_not_french = "New to Canada from a non-French-speaking country"
)

# The school's demographics, every school year in the lake (2022-23 to 2024-25, the years of the 2021 Census): one row per year and
# characteristic, from the Ministry's workbook.
demographics <- function(con, number) {
  tbl(con, "demographics") |>
    filter(
      org_level == "school",
      school_number == !!number,
      source == "school_information_workbook"
    ) |>
    # the board's and the province's shares come on the school's row (the data's own calculation from the schools, weighted by their
    # enrolment)
    select(school_year, indicator, school = percent, board = board_percent, province = province_percent) |>
    collect() |>
    filter(indicator %in% names(demographic_labels)) |>
    mutate(
      label = factor(demographic_labels[indicator], rev(demographic_labels)),
      year = short_year(school_year)
    )
}

# ---- the blocks

demographics_block <- function(number, con, years) {
  over_time <- demographics(con, number)
  reported <- filter(over_time, any(!is.na(school)), .by = label)
  current <- filter(over_time, school_year == max(school_year), !is.na(school)) |>
    mutate(ontario = province, label = fct_drop(label))
  cat("\n### Demographics\n\n")
  if (nrow(reported)) {
    cat("The shares of the school's students. The chart has the province's average beside them, and the table also the board's",
        str_c("(both averages are this site's calculation, ", short_year(max(over_time$school_year)), ").\n\n"))
  } else {
    cat("The Ministry reports no demographic shares for this school.\n\n")
  }
  # two drawings, each shown only where it fits (Bootstrap's display classes): the page's width, and a phone's
  if (nrow(current)) {
    cat("::: {.d-none .d-lg-block}\n\n")
    show_sized(demographics_figure(current, wrap = 60), rows_height(nrow(current), 1.2, 0.5), width = 10.5)
    cat("\n\n:::\n\n::: {.d-lg-none}\n\n")
    show_sized(demographics_figure(current), rows_height(nrow(current), 1.2, 0.62), width = 5.4)
    cat("\n\n:::\n\n")
  }
}

# The exact values, for quoting in a grant application or a plan; a characteristic with no value in any year is named under the table.
demographics_table_block <- function(number, con, years) {
  over_time <- demographics(con, number)
  reported <- filter(over_time, any(!is.na(school)), .by = label)
  if (nrow(reported)) {
    averages <- filter(over_time, school_year == max(school_year)) |>
      transmute(label, Board = round(board, 1), Province = round(province, 1))
    shares <- reported |>
      mutate(shown = share(school)) |>
      arrange(desc(label), year) |>
      select(`Share of students` = label, year, shown) |>
      pivot_wider(names_from = year, values_from = shown, values_fill = "–") |>
      left_join(averages, by = join_by(`Share of students` == label)) |>
      mutate(`Share of students` = as.character(`Share of students`), across(c(Board, Province), share))
    cat("\n")
    cat(knitr::knit_print(gt(shares) |> cols_align("center", -`Share of students`) |> cols_width(`Share of students` ~ gt::pct(40))))
    source_note(
      "Ministry of Education",
      str_c("school information and student demographics, ", year_range(reported$school_year),
            " (", short_year(years$school_information), " extracted ", long_date(years$directory_as_of), "; ",
            short_year(source_dates$preliminary_demographics), " preliminary). Income and parents' education: 2021 Census. ",
            "Board and Province: this site's calculation, the ", short_year(max(over_time$school_year)),
            " average of the schools' shares, weighted by enrolment")
    )
    cat(if (any(is.na(reported$school))) "– not reported that year.",
        not_reported(setdiff(demographic_labels, as.character(reported$label))), "\n\n")
  }
}

build_blocks(list(
  `demographics` = demographics_block,
  `demographics-table` = demographics_table_block
))
