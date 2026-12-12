# What students say: EQAO's questionnaire by topic, whichever grade is asked (a bar per grade, so the questions both grades answer stand
# together), each topic's history folded below it.
# Blocks: questionnaire (technology and language at home: blocks/home.R). Rscript blocks/questionnaire.R (README.md, Building)

source("R/block_setup.R")
source("R/figures.R")
source("R/questionnaire.R")

# The school's questionnaire answers in `year`, in three groups (agree, not sure or neither, disagree). The shares come from the counts,
# and the question's wording is EQAO's.
questionnaire_of <- function(con, number, year) {
  open_questionnaire(con, number) |>
    filter(school_year == !!year) |>
    collect() |>
    mutate(category = answers_3[response]) |>
    filter(!is.na(category)) |>
    summarise(
      percent = round(100 * sum(count) / first(respondents)),
      .by = c(assessment, indicator, question, category)
    ) |>
    # two open-data questions can share a wording (asked of different respondents): the page shows each wording once
    arrange(indicator) |>
    distinct(assessment, question, category, .keep_all = TRUE) |>
    mutate(
      theme = str_extract(indicator, "^[a-z]+"),
      assessment = factor(assessment, names(assessments))
    )
}

# The page's topics, in their order: what a question is about, whichever grade is asked it.
topics <- c(
  "Mathematics",
  "Reading and writing",
  "Thinking critically about information",
  "Perseverance",
  "Learning in groups",
  "Using technology"
)

topic_of <- function(indicator, question) {
  theme <- str_extract(indicator, "^[a-z]+")
  case_when(
    theme == "math" ~ "Mathematics",
    theme %in% c("interest", "confidence") ~ if_else(
      str_detect(question, "(?i)math"),
      "Mathematics",
      "Reading and writing"
    ),
    theme == "critical" ~ "Thinking critically about information",
    theme == "persevere" ~ "Perseverance",
    theme == "group" ~ "Learning in groups",
    theme %in% c("comfort", "good", "use") ~ "Using technology"
  )
}

# The share agreeing with each agree-or-disagree question, every school year of the open data (2021-22 on), the question's wording EQAO's.
questionnaire_history_of <- function(con, number) {
  rows <- questionnaire_rows(con)
  school <- filter(
    rows,
    org_level == "school",
    school_number == !!number
  )
  # the school's board and the province, in the school's language, the years and grades the school has
  here <- distinct(school, school_year, assessment, board_number, language)
  board <- rows |>
    filter(org_level == "board") |>
    semi_join(
      here,
      by = join_by(school_year, assessment, board_number, language)
    )
  province <- rows |>
    filter(org_level == "province") |>
    semi_join(here, by = join_by(school_year, assessment, language))
  list(School = school, Board = board, Province = province) |>
    map(\(x) collect(questionnaire_columns(x))) |>
    list_rbind(names_to = "who") |>
    filter(!is.na(answers_3[response])) |>
    summarise(
      percent = round(
        100 * sum(count[answers_3[response] == "agree"]) / first(respondents)
      ),
      .by = c(who, school_year, assessment, indicator, question)
    ) |>
    # one wording per question across the years: the latest year's
    mutate(
      question = last(question, order_by = school_year),
      .by = c(assessment, indicator)
    ) |>
    mutate(
      who = factor(who, names(colours)),
      theme = str_extract(indicator, "^[a-z]+"),
      assessment = factor(assessment, names(assessments))
    )
}

answer_colours <- brand_colours(c(
  agree = "level-4",
  not_sure = "level-below-1",
  disagree = "level-2"
))

answer_labels <- c(
  agree = "Agree",
  not_sure = "Not sure",
  disagree = "Disagree"
)

strip_height <- function(n) 1.1 + 1.9 * n

# Question titles over their panels, at the left.
strip_theme <- function() {
  theme(
    strip.text = element_text(hjust = 0, size = 12, face = "bold"),
    strip.background = element_blank(),
    panel.spacing.y = unit(0.35, "lines")
  )
}

# Shares over the years, a strip per question: its name, then a line with every year's share written at its point, all
# strips on the same 0 to 100 scale so a small change does not look large. One column, so it reads on a phone.
strip_figure <- function(rows, what, title) {
  rows <- rows |>
    mutate(
      year = factor(year, sort(unique(year))),
      who = fct_drop(who),
      label = fct_drop(fct_relabel(label, \(x) str_wrap(x, 46)))
    ) |>
    filter(!is.na(percent))
  alt <- str_c(
    "Line chart, ",
    title,
    ": the share of ",
    what,
    " in each school year. ",
    str_c(
      map_chr(levels(rows$label), \(l) {
        at <- filter(rows, label == l) |> arrange(who, year)
        str_c(
          str_replace_all(l, "\n", " "),
          ": ",
          values_text(str_c(at$who, " ", at$year), at$percent)
        )
      }),
      collapse = ". "
    ),
    "."
  )
  # the school's number is under its point where a thin line is above it
  school <- rows |>
    mutate(under = percent < max(percent), .by = c(label, year)) |>
    filter(who == "School")
  ggplot(rows, aes(year, percent, colour = who)) +
    geom_line(
      data = filter(rows, who != "School"),
      aes(group = who),
      linewidth = 0.5
    ) +
    # the school's line on top
    geom_line(data = school, aes(group = who), linewidth = 0.9) +
    geom_point(data = school, size = 2.4, show.legend = FALSE) +
    geom_text(
      data = school,
      aes(label = pct(percent), vjust = if_else(under, 1.8, -0.8)),
      size = 4,
      show.legend = FALSE
    ) +
    facet_wrap(vars(label), ncol = 1) +
    scale_colour_manual(values = line_colours, limits = names(line_colours)) +
    scale_x_discrete(drop = FALSE, expand = expansion(add = 0.35)) +
    scale_y_continuous(
      limits = c(0, 100),
      breaks = c(0, 100),
      labels = \(x) str_c(x, "%"),
      expand = expansion(mult = c(0.25, 0.35))
    ) +
    coord_cartesian(clip = "off") +
    labs(x = NULL, y = NULL, title = title, alt = alt) +
    theme_site() +
    strip_theme() +
    theme(
      axis.text.y = element_text(size = 9, colour = brand_colour("muted-text")),
      legend.position = "top",
      # the fold-out's colour shows through
      rect = element_blank(),
      plot.background = element_blank(),
      panel.background = element_blank(),
      legend.background = element_blank(),
      legend.key = element_blank()
    )
}

# Charts over the years, folded: HTML's own disclosure element (Quarto's collapsed callout puts ARIA attributes on a div without a role:
# axe aria-allowed-attr). A figure per grade, side by side on a wide screen.
fold_out <- function(title, rows, what, note = "") {
  grades <- levels(fct_drop(rows$assessment))
  cat(
    "\n\n<details class=\"history\">\n<summary>",
    title,
    ": over the years</summary>\n\n",
    note,
    # one grade's figure is in the middle (show_wide()'s class)
    if (length(grades) > 1) {
      "\n\n::: {layout-ncol=2}\n\n"
    } else {
      "\n\n::: {.wide-figure}\n\n"
    },
    sep = ""
  )
  for (a in grades) {
    at <- filter(rows, assessment == a) |> mutate(label = fct_drop(label))
    show_sized(
      strip_figure(at, what, grade_names[[a]]),
      strip_height(nlevels(at$label))
    )
    cat("\n\n")
  }
  cat(":::\n\n</details>\n\n")
}

# ---- the blocks

# The section's introduction speaks for the answers about home too (blocks/home.R), which follow it.
questionnaire_block <- function(number, con, years) {
  answers <- questionnaire_of(con, number, years$questionnaire) |>
    mutate(topic = topic_of(indicator, question)) |>
    filter(!is.na(percent))
  home <- home_of(con, number, years$questionnaire) |>
    rename(category = response)
  history <- questionnaire_history_of(con, number) |>
    mutate(topic = topic_of(indicator, question)) |>
    filter(
      n_distinct(school_year[who == "School" & !is.na(percent)]) > 1,
      .by = c(assessment, indicator)
    )
  if (nrow(answers) || nrow(home)) {
    cat(
      str_c(
        "\n## What students say\n\nEQAO's questionnaire, ",
        short_year(years$questionnaire),
        ". Every grade that was asked a question"
      ),
      "has its bar.",
      "Where a bar stops short of 100%, the rest skipped the question (or it is rounding).",
      if (any(home$assessment == "G10")) {
        "Grade 10: the first-time eligible students of the OSSLT."
      },
      if (any(answers$assessment %in% c("G3", "G6"))) {
        "Grades 3 and 6: the students who wrote the reading test."
      },
      "\n\n"
    )
  }
  for (t in intersect(topics, answers$topic)) {
    rows <- filter(answers, topic == t) |> arrange(indicator)
    cat("\n### ", t, "\n\n", sep = "")
    show_wide(
      answers_figure(rows, answer_labels, answer_colours),
      answers_height(rows)
    )
    eqao_note(years$questionnaire, "EQAO open data, student questionnaire")
    past <- filter(history, topic == t) |> arrange(indicator)
    if (nrow(past)) {
      fold_out(
        t,
        transmute(
          past,
          assessment,
          label = fct_inorder(question),
          year = short_year(school_year),
          percent,
          who
        ),
        "students agreeing with each question",
        str_c(
          "The share agreeing, every year EQAO asked (EQAO open data, ",
          year_range(past$school_year),
          "): the school, and thinner its board and the province."
        )
      )
    }
  }
}

build_blocks(list(
  `questionnaire` = questionnaire_block
))
