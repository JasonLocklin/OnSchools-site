# EQAO's results: the latest year's table, the share at the standard over the years, and the latest year's achievement levels.
# Blocks: latest-table, achievement, levels. Rscript blocks/results.R (README.md, Building)

source("R/block_setup.R")
source("R/figures.R")
suppressPackageStartupMessages(library(gt))

# The school's achievement levels, each year (Grade 10: successful and not yet successful).
levels_of <- function(con, number) {
  tbl(con, "levels") |>
    filter(org_level == "school", school_number == !!number) |>
    grade_10_first_time() |>
    select(
      school_year,
      assessment,
      subject,
      outcome,
      outcome_order,
      percent,
      province_percent
    ) |>
    collect() |>
    mutate(assessment = factor(assessment, names(assessments)))
}

# The same, short: "24-25".
short_season <- function(year) str_c(str_sub(year - 1, 3), "-", str_sub(year, 3))

# The share at the standard over the years, one subject: one line each for the school, its board and the province, the school's
# latest value written at the end of its line.
trend_figure <- function(rows) {
  long <- rows |>
    pivot_longer(
      c(school, board, province),
      names_to = "who",
      values_to = "percent"
    ) |>
    mutate(
      who = factor(str_to_title(who), names(colours)),
      subject = subjects[subject]
    ) |>
    filter(!is.na(percent)) |>
    # drawn last, so the school's line and points are on top
    arrange(desc(who))
  # The school's last value, written past the last year (so it never sits on the other lines); its year is named when it is older.
  last_year <- max(long$year)
  latest <- long |>
    filter(who == "School") |>
    slice_max(year, n = 1, by = subject) |>
    mutate(
      label = if_else(
        year == last_year,
        pct(percent),
        str_c(pct(percent), "\n(", short_season(year), ")")
      )
    )
  years <- season(long$year)
  alt <- str_c(
    "Line chart, ",
    long$subject[1],
    ": the share of students meeting the provincial standard each year, for the school, its board and the province. ",
    str_c(
      map_chr(levels(droplevels(long$who)), \(w) {
        at <- long$who == w
        str_c(w, ": ", values_text(years[at], long$percent[at]))
      }),
      collapse = ". "
    ),
    "."
  )
  ggplot(long, aes(year, percent, colour = who, shape = who)) +
    geom_line(aes(group = fct_rev(who)), linewidth = 0.9) +
    geom_point(size = 2.2) +
    geom_text(
      data = latest,
      aes(x = last_year + 0.25, label = label),
      hjust = 0,
      lineheight = 0.9,
      size = 4.5,
      fontface = "bold",
      show.legend = FALSE
    ) +
    scale_x_continuous(
      breaks = unique(long$year),
      labels = short_season,
      expand = expansion(mult = c(0.05, 0.35))
    ) +
    scale_y_continuous(limits = c(0, 100), labels = \(x) str_c(x, "%")) +
    scale_colour_manual(values = colours) +
    scale_shape_manual(values = shapes) +
    labs(title = long$subject[1], x = NULL, y = NULL, alt = alt) +
    coord_cartesian(clip = "off") +
    theme_site()
}

level_colours <- brand_colours(c(
  below_level_1 = "level-below-1",
  level_1 = "level-1",
  level_2 = "level-2",
  level_3 = "level-3",
  level_4 = "level-4",
  not_yet_successful = "level-2",
  successful = "level-4"
))

level_labels <- c(
  below_level_1 = "Below level 1",
  level_1 = "Level 1",
  level_2 = "Level 2",
  level_3 = "Level 3",
  level_4 = "Level 4",
  not_yet_successful = "Not yet successful",
  successful = "Successful"
)

# The latest year's achievement levels of one subject: a stacked column for the school and one for the province, the lowest level at the
# bottom. A dark line marks the provincial standard: between levels 2 and 3, or for the OSSLT between not yet successful and successful.
# Beside each line (not for the OSSLT) are the shares above and beneath the standard, and the subtitle says which. These shares are EQAO's
# published share (`met`, one row per who), because the rounded levels can add up to a point off.
below_standard <- c("below_level_1", "level_1", "level_2", "not_yet_successful")

levels_figure <- function(rows, met) {
  long <- rows |>
    pivot_longer(
      c(percent, province_percent),
      names_to = "who",
      values_to = "share"
    ) |>
    mutate(
      who = factor(
        if_else(who == "percent", "School", "Province"),
        c("School", "Province")
      ),
      outcome = factor(outcome, names(level_labels)),
      subject = factor(subjects[subject], subjects)
    ) |>
    filter(!is.na(share))
  osslt <- "successful" %in% long$outcome
  standard <- long |>
    summarise(
      boundary = sum(share[outcome %in% below_standard]),
      .by = who
    ) |>
    inner_join(met, by = "who") |>
    filter(!is.na(met)) |>
    mutate(label = pct(met), label_under = pct(100 - met))
  alt <- str_c(
    "Stacked columns, ",
    long$subject[1],
    ": the school's and the province's students by level of achievement. ",
    str_c(
      map_chr(levels(droplevels(long$who)), \(w) {
        at <- filter(long, who == w)
        share_met <- filter(standard, who == w)$met
        str_c(
          w,
          ": ",
          values_text(level_labels[as.character(at$outcome)], at$share),
          if (length(share_met)) {
            str_c(
              "; ",
              pct(share_met),
              if (osslt) " successful" else " met the standard",
              if (!osslt) str_c(", ", pct(100 - share_met), " not yet")
            )
          }
        )
      }),
      collapse = ". "
    ),
    "."
  )
  ggplot(long, aes(who, share, fill = outcome)) +
    geom_col(width = 0.46, position = position_stack(reverse = TRUE)) +
    geom_text(
      aes(
        label = if_else(share >= 8, pct(share), ""),
        colour = ink(level_colours[as.character(outcome)]),
        group = outcome
      ),
      position = position_stack(vjust = 0.5, reverse = TRUE),
      size = 4
    ) +
    scale_colour_identity() +
    geom_segment(
      data = standard,
      aes(
        x = as.numeric(who) - 0.28,
        xend = as.numeric(who) + 0.28,
        y = boundary,
        yend = boundary
      ),
      inherit.aes = FALSE,
      linewidth = 0.7,
      colour = brand_colour("ink")
    ) +
    # beside the right end of its line, the share that met the standard above it and the rest beneath it (not for the OSSLT: its two
    # parts are labelled already)
    geom_text(
      data = filter(standard, !osslt),
      aes(as.numeric(who) + 0.3, boundary, label = label),
      inherit.aes = FALSE,
      hjust = 0,
      vjust = -0.3,
      size = 4.2,
      fontface = "bold"
    ) +
    geom_text(
      data = filter(standard, !osslt),
      aes(as.numeric(who) + 0.3, boundary, label = label_under),
      inherit.aes = FALSE,
      hjust = 0,
      vjust = 1.3,
      size = 4.2
    ) +
    scale_fill_manual(values = level_colours, labels = level_labels) +
    scale_y_continuous(labels = \(x) str_c(x, "%")) +
    # room right of each column for the share beside the line (none on the OSSLT)
    scale_x_discrete(
      expand = expansion(add = c(0.5, if (osslt) 0.5 else 0.8))
    ) +
    coord_cartesian(clip = "off") +
    labs(
      title = as.character(long$subject[1]),
      subtitle = if (!osslt) {
        "Above the line: met the standard\n(levels 3 and 4)\nBeneath it: not yet"
      },
      x = NULL,
      y = NULL,
      alt = alt
    ) +
    guides(fill = guide_legend(nrow = 2)) +
    theme_site()
}

# Fully participating over all students as a small fraction (HTML: a screen reader says "54 of 58"). The count alone where EQAO gives
# no total, and NA (the table shows a dash) where it gives neither.
participants <- function(fully, all) {
  case_when(
    is.na(fully) ~ NA_character_,
    is.na(all) ~ as.character(fully),
    .default = str_c(
      "<span class=\"frac\"><sup>", fully, "</sup><span aria-hidden=\"true\">&frasl;</span>",
      "<span class=\"visually-hidden\"> of </span><sub>", all, "</sub></span>"
    )
  )
}

# A grade's figures side by side on a wide screen, one per subject (Quarto's layout stacks them below 768 pixels). Grades with one
# subject (9 and 10) share a row, each under its heading. The order is by assessment, then subject code, whatever the order of the rows.
# `draw(grade, subject)` makes one figure: 3.5 by `paired_height` inches beside another, 4.6 by `height` alone.
figures_by_grade <- function(rows, height, paired_height, draw) {
  grades <- distinct(rows, assessment, subject) |>
    mutate(alone = n() == 1, .by = assessment) |>
    arrange(alone, assessment, subject)
  heading <- \(a) cat("\n\n#### ", assessments[[a]], "\n\n", sep = "")
  open <- \(n) cat("\n\n::: {layout-ncol=", n, "}\n\n", sep = "")
  close <- \() cat("\n\n:::\n\n")
  for (a in unique(as.character(filter(grades, !alone)$assessment))) {
    at <- filter(grades, assessment == a)$subject
    heading(a)
    open(length(at))
    for (s in at) {
      show_figure(draw(a, s), 3.5, paired_height)
      cat("\n\n")
    }
    close()
  }
  alone <- filter(grades, alone)
  if (nrow(alone)) {
    open(max(2, nrow(alone)))
    pwalk(alone, \(assessment, subject, ...) {
      cat("\n\n:::: {}\n\n")
      heading(as.character(assessment))
      show_sized(
        draw(as.character(assessment), subject),
        height,
        width = 4.6
      )
      cat("\n\n::::\n\n")
    })
    close()
  }
}

# ---- the blocks

latest_table_block <- function(number, con, years) {
  results <- achievement(con, number)
  latest <- max(results$year, -Inf)
  if (nrow(results)) {
    cat("The share of students meeting the provincial standard (level 3 or 4; Grade 10: successful on the OSSLT, first-time eligible),",
        "for the school, its board and the province.\n\n")
    latest_table <- results |>
      arrange(assessment, subject, year) |>
      # matched on the year, so a year with no result shows no change rather than one against an older year
      mutate(
        previous = school[match(year - 1L, year)],
        three_before = school[match(year - 3L, year)],
        .by = c(assessment, subject)
      ) |>
      filter(year == latest) |>
      transmute(
        Grade = assessments[as.character(assessment)], Subject = subjects[subject], Students = participants(students, registered),
        School = coalesce(pct(school), "–"), `1-year change` = change(school, previous),
        `3-year change` = change(school, three_before), Board = coalesce(pct(board), "–"), Province = coalesce(pct(province), "–")
      ) |>
      gt(groupname_col = "Grade") |>
      tab_spanner("Change", c(`1-year change`, `3-year change`)) |>
      cols_label(`1-year change` = "1 yr", `3-year change` = "3 yr") |>
      cols_align("center", -Subject) |>
      fmt_passthrough(Students, escape = FALSE) |>
      sub_missing(missing_text = "–")
    cat("\n### The latest results, ", short_year(str_c(latest - 1, "-", latest)), "\n\n", sep = "")
    cat(knitr::knit_print(latest_table))
    # With fewer than 30 students, two or three students move the share by 10 points, so a large change can mean little.
    cat("\n\nStudents: the number who fully participated, over the number of students in the grade. The shares are of those who fully",
        "participated.")
    dashes <- any(str_detect(unlist(latest_table[["_data"]]), "^–$"), na.rm = TRUE)
    if (dashes) cat(" – EQAO reports no value, or there is no earlier year.")
    if (any(filter(results, year == latest)$students < 30, na.rm = TRUE)) {
      cat(" Where it is small (under 30), a few students change the share by several points from one year to the next, so the trend over",
          "several years says more than one year's change.")
    }
    eqao_note(filter(results, year > latest - 3)$school_year)
  } else {
    cat("\nEQAO publishes no results for this school.\n\n")
  }
}

achievement_block <- function(number, con, years) {
  results <- achievement(con, number)
  shown <- filter(results, any(!is.na(school)), .by = c(assessment, subject))
  if (nrow(shown)) {
    cat("\n### Results over the years\n\n")
    figures_by_grade(shown, 3.6, 3.2, \(a, s) trend_figure(filter(shown, assessment == a, subject == s)))
    eqao_note(shown$school_year)
  }
}

# a subject with no share for the school is left out
levels_block <- function(number, con, years) {
  results <- achievement(con, number)
  latest <- max(results$year, -Inf)
  latest_year <- str_c(latest - 1, "-", latest)
  now <- filter(levels_of(con, number), school_year == latest_year) |>
    filter(any(!is.na(percent)), .by = c(assessment, subject))
  if (nrow(now)) {
    cat("\n### Achievement levels, ", short_year(latest_year), "\n\n", sep = "")
    figures_by_grade(now, 4.8, 4.6, \(a, s) {
      met <- filter(results, assessment == a, subject == s, year == latest)
      marks <- tibble(who = factor(c("School", "Province")), met = c(met$school[1], met$province[1]))
      levels_figure(filter(now, assessment == a, subject == s), marks)
    })
    eqao_note(latest_year)
  }
}

build_blocks(list(
  `latest-table` = latest_table_block,
  `achievement` = achievement_block,
  `levels` = levels_block
))
