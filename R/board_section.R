# The section about a school's board at the end of its page: two small tables per board, written once by make_pages.R into
# board_sections/ and included as text by every page of the board's schools, so no page computes it again.

# the outcomes shown, in their order; the year or the Grade 9 cohort is the data's (outcome_label())
outcome_labels <- c(
  credits_by_end_of_grade_10 = "Credit accumulation by the end of Grade 10",
  credits_by_end_of_grade_11 = "Credit accumulation by the end of Grade 11",
  graduated_in_four_years = "Graduated within four years",
  graduated_in_five_years = "Graduated within five years"
)
outcome_label <- function(indicator, school_year, cohort) {
  str_c(
    outcome_labels[indicator],
    if_else(
      cohort == "none" | is.na(cohort),
      str_c(" (", short_year(school_year), ")"),
      str_c(" (entered Grade 9 in ", short_year(cohort), ")")
    )
  )
}

board_data <- function(con) {
  years <- data_years(con)
  list(
    years = years,
    schools = tbl(con, "school_directory") |>
      filter(in_ministry_directory == 1) |>
      left_join(
        tbl(con, "enrolment") |>
          filter(school_year == !!years$enrolment) |>
          select(school_number, enrolment = count),
        by = "school_number"
      ) |>
      select(
        board_number,
        board_name,
        school_level,
        starts_with("offers_fsl_"),
        enrolment
      ) |>
      collect() |>
      mutate(school_level = words(school_level)),
    outcomes = tbl(con, "board_outcomes") |>
      filter(org_level == "board", school_year == !!years$board_outcomes, percent_na_reason == "none") |>
      collect()
  )
}

# The lines of one board's section. A row whose value the Ministry does not give is left out.
board_section <- function(data, board) {
  schools <- filter(data$schools, board_number == board)
  french <- schools |>
    pivot_longer(
      c(offers_fsl_core, offers_fsl_extended, offers_fsl_immersion),
      names_to = "program",
      names_prefix = "offers_fsl_"
    ) |>
    filter(value %in% 1) |>
    count(program)
  outcomes <- filter(data$outcomes, board_number == board)
  outcomes <- outcomes[match(names(outcome_labels), outcomes$indicator), ] |>
    filter(!is.na(indicator))
  levels <- count(schools, school_level)
  students <- sum(schools$enrolment, na.rm = TRUE)
  details <- tibble(
    Item = c(
      str_c(levels$school_level, " schools"),
      if (students > 0) {
        str_c("Students (", short_year(data$years$enrolment), ", the sum of its schools' rounded enrolment)")
      },
      sprintf(
        "Schools offering French: %s (%s)",
        str_to_sentence(french$program),
        short_year(source_dates$french_programs)
      )
    ),
    Details = c(
      as.character(levels$n),
      if (students > 0) format(students, big.mark = ","),
      as.character(french$n)
    )
  )
  shares <- tibble(
    `Share of students` = outcome_label(outcomes$indicator, outcomes$school_year, outcomes$grade_9_cohort),
    Board = sprintf("%s%%", outcomes$percent),
    Province = sprintf("%s%%", outcomes$province_percent)
  )
  c(
    "## The school board",
    "",
    str_c("[", schools$board_name[1], "](../boards/", board, ".html)"),
    "",
    table_lines(
      gt::gt(details, rowname_col = "Item") |>
        gt::cols_align("left", Details) |>
        gt::cols_width(Item ~ gt::pct(75), Details ~ gt::pct(25))
    ),
    "",
    board_source(
      str_c(
        "school information ",
        # two sources: their year is written once while they share it
        if (data$years$school_information != source_dates$french_programs) str_c(short_year(data$years$school_information), " "),
        "and French programs ", short_year(source_dates$french_programs),
        " (school information extracted ", long_date(data$years$directory_as_of), ")"
      )
    ),
    if (nrow(shares)) {
      c(
        "",
        table_lines(
          gt::gt(shares) |> gt::cols_align("center", -`Share of students`)
        ),
        "",
        board_source(
          str_c(
            "school board achievements and progress, ", short_year(data$years$board_outcomes),
            " (updated ", source_dates$board_outcomes_updated, ")"
          )
        )
      )
    }
  )
}

# The source and date under a table, as source_note() writes it on the page.
board_source <- function(date) {
  str_c(
    '```{=html}\n<p class="source">Source: <a href="#using-this-data">Ministry of Education</a>, ',
    date,
    "</p>\n```"
  )
}

# A gt table as raw HTML lines, as knitr prints it on the page (the same styles as the page's other tables).
table_lines <- function(table) {
  table <- gt::tab_options(table, table.width = gt::pct(100))
  c(
    "```{=html}",
    as.character(gt::as_raw_html(table, inline_css = FALSE)),
    "```"
  )
}
