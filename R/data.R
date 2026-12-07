# The data of one school's page, read from OnSchools's tables (OnSchools::onschools_connect()): EQAO's open data and the Ministry's
# school information. Each function returns a tidy tibble.

suppressPackageStartupMessages({
  library(dplyr)
  library(stringr)
  library(DBI)
  library(duckdb)
  library(dbplyr)
})

assessments <- c(
  G3 = "Grade 3",
  G6 = "Grade 6",
  G9 = "Grade 9",
  G10 = "Grade 10 literacy (OSSLT)"
)
# the grades' names beside a question's answers
grade_names <- c(
  G3 = "Grade 3",
  G6 = "Grade 6",
  G9 = "Grade 9",
  G10 = "Grade 10"
)
subjects <- c(
  reading = "Reading",
  writing = "Writing",
  mathematics = "Mathematics",
  literacy = "Literacy"
)

# A coded value (snake_case) as words for a page: "protestant_separate" is "Protestant Separate".
words <- function(x) str_to_title(str_replace_all(x, "_", " "))

# "2024-2025" as "2024-25".
short_year <- function(school_year) {
  str_c(str_sub(school_year, 1, 5), str_sub(school_year, 8, 9))
}
# A date as the pages write it: "October 16, 2026".
long_date <- function(date) str_c(format(date, "%B"), " ", as.integer(format(date, "%d")), ", ", format(date, "%Y"))

# ---- the data's years and dates
# The latest school year of each table that a page shows one year of, and the dates the Ministry's lists were taken, read from the
# release: a new release labels and filters its pages itself. Each page reads them once.
data_years <- function(con) {
  latest <- \(table, ...) {
    tbl(con, table) |>
      filter(...) |>
      summarise(year = max(school_year, na.rm = TRUE)) |>
      pull(year)
  }
  as_of <- \(table) tbl(con, table) |> summarise(date = max(as_of_date, na.rm = TRUE)) |> pull(date)
  list(
    enrolment = latest("enrolment"),
    enrolment_first = tbl(con, "enrolment") |> summarise(year = min(school_year, na.rm = TRUE)) |> pull(year),
    enrolment_by_grade = latest("enrolment_by_grade"),
    shsm = latest("shsm_programs"),
    school_information = latest("demographics", source == "school_information_workbook"),
    questionnaire = latest("questionnaire"),
    profile = latest("profile"),
    board_outcomes = latest("board_outcomes"),
    directory_as_of = as_of("school_directory"),
    child_care_as_of = as_of("school_child_care")
  )
}
# What the release does not record, so written here: the one place to change for a new release.
source_dates <- list(
  # the school year of the French as a second language list (the directory's offers_fsl_ columns have no year)
  french_programs = "2024-2025",
  # the school information workbook's year whose figures the Ministry calls preliminary
  preliminary_demographics = "2023-2024",
  enrolment_updated = "August 2026",
  board_outcomes_updated = "November 2026",
  eqao_retrieved = "October 2026",
  # the OpenStreetMap extract of the local maps (prepare_osm.R)
  map_data = "November 2026"
)

# The Ministry's record of the school, and its enrolment in `year`.
school_info <- function(con, number, year) {
  enrolment <- tbl(con, "enrolment") |>
    filter(school_number == !!number, school_year == !!year) |>
    select(school_number, enrolment = count)
  tbl(con, "school_directory") |>
    filter(school_number == !!number) |>
    left_join(enrolment, by = "school_number") |>
    collect()
}

# Grade 10 is read for first-time eligible students, both administrations; the other grades are kept whole.
grade_10_first_time <- function(x) {
  filter(
    x,
    assessment != "G10" |
      (eligibility == "first_time_eligible" & administration == "overall")
  )
}

# The share of students at the provincial standard, for the school, its board and the province, every year in the open data.
achievement <- function(con, number) {
  tbl(con, "results") |>
    filter(org_level == "school", school_number == !!number) |>
    grade_10_first_time() |>
    select(
      school_year,
      assessment,
      subject,
      students = fully_participating_count,
      registered = registered_count,
      school = met_standard_percent,
      board = board_met_standard_percent,
      province = province_met_standard_percent,
      reason = met_standard_percent_na_reason
    ) |>
    collect() |>
    mutate(
      year = as.integer(str_sub(school_year, 6, 9)),
      assessment = factor(assessment, names(assessments))
    ) |>
    arrange(assessment, subject, year)
}

# Each open-data answer and the group it counts in.
answers_3 <- c(
  agree = "agree",
  not_sure = "not_sure",
  disagree = "disagree",
  strongly_agree = "agree",
  somewhat_agree = "agree",
  neither = "not_sure",
  somewhat_disagree = "disagree",
  strongly_disagree = "disagree"
)
