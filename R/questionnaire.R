# The questionnaire's helpers that blocks/questionnaire.R and blocks/home.R share: EQAO's questionnaire rows of a school, the answers

# about home (technology and language), and the answers' figure.

# The open data's questionnaire rows of one school. Grades 3 and 6 count the students who wrote the reading test: the open data counts
# each question once per test written, and reading is the one test every school has. Grades 9 and 10 count all respondents (Grade 10
# first-time eligible, both sittings, as EQAO's page shows them). The base counts missing responses, but the page does not show them.
open_questionnaire <- function(con, number) {
  questionnaire_rows(con) |>
    filter(org_level == "school", school_number == !!number) |>
    questionnaire_columns()
}

# The columns the page reads, under the page's names.
questionnaire_columns <- function(x) {
  select(
    x,
    school_year,
    assessment,
    indicator = question,
    question = question_text,
    response,
    count,
    respondents = base_count
  )
}

questionnaire_rows <- function(con) {
  tbl(con, "questionnaire") |>
    filter(
      (assessment %in% c("G3", "G6") & subject == "reading") |
        assessment == "G9" |
        (assessment == "G10" & eligibility == "first_time_eligible" & administration == "overall"),
      response != "response_missing"
    )
}

# Access to technology and language at home, the latest year: each answer's share of the respondents, in the answer's order.
home_answers <- list(
  access = c(
    almost_never = "Almost never",
    never = "Never",
    hardly_ever = "Hardly ever",
    sometimes = "Sometimes",
    often = "Often",
    most_of_the_time = "Most of the time",
    all_the_time = "All the time"
  ),
  home_language = c(
    only_english = "Only English",
    mostly_english = "Mostly English",
    english_and_other_equally = "English and another language equally",
    mostly_other_language = "Mostly another language",
    only_other_language = "Only another language"
  ),
  first_language = c(yes = "Yes", not_sure = "Not sure", no = "No")
)

home_questions <- c(
  access_computer = "A computer at home",
  access_internet = "A strong Internet connection at home for school work",
  access_tablet = "A tablet at home",
  access_smartphone = "A smartphone at home",
  home_language_speak_at_home = "The language I speak at home",
  home_language_spoken_to_at_home = "The language I am spoken to in at home",
  home_language_eng_french = "English is the first language I learned at home"
)

home_of <- function(con, number, year) {
  open_questionnaire(con, number) |>
    filter(
      school_year == !!year,
      str_detect(indicator, "^(access|home_language)_")
    ) |>
    collect() |>
    mutate(
      percent = round(100 * count / respondents),
      theme = case_when(
        str_starts(indicator, "access") ~ "access",
        indicator == "home_language_eng_french" ~ "first_language",
        .default = "home_language"
      ),
      question = home_questions[indicator],
      assessment = factor(assessment, names(assessments))
    ) |>
    filter(
      !is.na(question),
      !is.na(percent),
      response %in% names(unlist(unname(home_answers)))
    )
}

# The answers to each question: the question on a line of its own, then a stacked bar for each grade that was asked it, every share of
# 8% or more written in its segment. A smaller share of the last answer is written past the bar's end. `labels` name the answers in their
# order, and `fills` colour them.
answers_figure <- function(rows, labels, fills) {
  rows <- rows |>
    mutate(
      category = factor(category, intersect(names(labels), category)),
      grade = unname(grade_names[as.character(assessment)])
    ) |>
    arrange(indicator, assessment, category) |>
    mutate(end = sum(percent, na.rm = TRUE), .by = c(question, grade))
  # the figure's lines from the top: a question (no grade), then its grades
  lines <- rows |>
    distinct(question, grade) |>
    reframe(grade = c("", grade), .by = question)
  alt <- rows |>
    summarise(
      values = str_c(
        grade[1],
        ": ",
        values_text(labels[as.character(category)], percent)
      ),
      .by = c(question, grade)
    ) |>
    summarise(
      values = str_c(question[1], " ", str_c(values, collapse = "; ")),
      .by = question
    )

  ggplot(rows, aes(percent, str_c(question, grade), group = category)) +
    geom_col(
      aes(fill = category),
      width = 0.7,
      colour = brand_colour("paper"),
      position = position_stack(reverse = TRUE)
    ) +
    geom_text(
      aes(
        label = if_else(percent >= 8, pct(percent), ""),
        colour = ink(fills[as.character(category)])
      ),
      position = position_stack(vjust = 0.5, reverse = TRUE),
      size = 3.8
    ) +
    # a last answer too narrow for its value has it beside the bar
    geom_text(
      aes(end + 1, label = pct(percent)),
      filter(rows, category == last(levels(category)), percent < 8),
      hjust = 0,
      size = 3.8,
      colour = brand_colour("ink")
    ) +
    geom_text(
      aes(0, question, label = str_wrap(question, 56)),
      filter(lines, grade == ""),
      inherit.aes = FALSE,
      hjust = 0,
      vjust = 0.5,
      size = 4.2,
      fontface = "bold",
      colour = brand_colour("ink"),
      lineheight = 0.95
    ) +
    scale_y_discrete(
      limits = rev(str_c(lines$question, lines$grade)),
      labels = rev(lines$grade)
    ) +
    scale_x_continuous(
      breaks = seq(0, 100, 25),
      labels = \(x) str_c(x, "%"),
      expand = expansion(mult = c(0, 0.1))
    ) +
    scale_colour_identity() +
    scale_fill_manual(values = fills, labels = \(x) str_wrap(labels[x], 18)) +
    guides(
      fill = guide_legend(
        ncol = if (sum(nchar(labels[levels(rows$category)])) > 24) 2 else 3,
        byrow = TRUE
      )
    ) +
    coord_cartesian(clip = "off") +
    labs(
      x = NULL,
      y = NULL,
      alt = str_c(
        "Stacked bars: the students' answers to each question, by grade. ",
        str_c(alt$values, collapse = ". "),
        "."
      )
    ) +
    theme_site() +
    theme(panel.grid.major.y = element_blank(), axis.ticks.y = element_blank())
}

# Its height: the legend and axis, then each question's lines and bars.
answers_height <- function(rows, fixed = 1.3) {
  asked <- distinct(rows, question, assessment) |> count(question)
  fixed +
    sum(
      0.2 *
        (str_count(str_wrap(asked$question, 56), "\n") + 1) +
        0.18 +
        0.36 * asked$n
    )
}

# The questions' figures: in the middle, wider than a phone needs (styles.css), one column.
show_wide <- function(plot, height) {
  cat("\n\n::: {.wide-figure}\n\n")
  show_sized(plot, height, width = 6)
  cat("\n\n:::\n\n")
}
