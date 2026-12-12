# How many students, over the years and by grade (the Ministry's counts, rounded to 5), side by side on a wide screen.
# Blocks: enrolment. Rscript blocks/enrolment.R (README.md, Building)

source("R/block_setup.R")
source("R/figures.R")

# The school's enrolment each school year since 2011-12 (the Ministry's, rounded to 5).
enrolment_of <- function(con, number) {
  tbl(con, "enrolment") |>
    filter(school_number == !!number) |>
    select(school_year, count, count_na_reason) |>
    collect() |>
    mutate(year = as.integer(str_sub(school_year, 6, 9))) |>
    arrange(year)
}

# The school's enrolment by grade in `year`. The grades the school does not have are left out.
grades_of <- function(con, number, year) {
  tbl(con, "enrolment_by_grade") |>
    filter(school_number == !!number, school_year == !!year, count_na_reason != "not_applicable") |>
    select(grade, count, count_na_reason) |>
    collect() |>
    mutate(grade = factor(grade, c("JK", "SK", 1:12)))
}

# The school's enrolment each year: a line, the first and the latest counts written on it (rounded to 5 by the Ministry).
enrolment_figure <- function(rows) {
  shown <- filter(rows, !is.na(count))
  years <- season(rows$year)
  ends <- filter(shown, year %in% range(year))
  counts <- arrange(shown, year)$count
  n <- length(counts)
  rises <- isTRUE(counts[2] >= counts[1])
  falls <- isTRUE(counts[n] < counts[n - 1])
  alt <- str_c(
    "Line chart: the students enrolled each school year. ",
    str_c(
      years,
      " ",
      if_else(
        is.na(rows$count),
        "not reported",
        format(rows$count, big.mark = ",")
      ),
      collapse = "; "
    ),
    "."
  )
  ggplot(shown, aes(year, count)) +
    geom_line(colour = colours[["School"]], linewidth = 0.9) +
    geom_point(colour = colours[["School"]], size = 2) +
    geom_text(
      data = ends,
      # the first count anchored at its left, the latest at its right, so neither runs off the panel
      aes(
        label = format(count, big.mark = ","),
        hjust = if_else(year == min(year), 0, 1),
        # the first count under its point when the line rises from it, the last when it falls to it, so the line never crosses them
        vjust = if_else(
          (year == min(year) & rises) | (year == max(year) & falls),
          2,
          -1
        )
      ),
      size = 4,
      colour = colours[["School"]],
      fontface = "bold"
    ) +
    scale_x_continuous(
      breaks = \(l) seq(ceiling(l[1]), floor(l[2]), by = 4),
      labels = season
    ) +
    scale_y_continuous(
      limits = c(0, NA),
      labels = \(x) format(x, big.mark = ","),
      expand = expansion(mult = c(0, 0.2))
    ) +
    coord_cartesian(clip = "off") +
    labs(title = "Students enrolled", x = NULL, y = NULL, alt = alt) +
    theme_site() +
    # room for the last year's label
    theme(plot.margin = margin(5, 22, 5, 5))
}

# The school's enrolment by grade in `year` ("2024-2025"): a column per grade, its count written on it.
grades_figure <- function(rows, year) {
  label <- if_else(
    is.na(rows$count),
    "<10",
    format(rows$count, big.mark = ",", trim = TRUE)
  )
  alt <- str_c(
    "Column chart: the students enrolled in each grade, ",
    short_year(year),
    ". ",
    str_c(
      "Grade ",
      rows$grade,
      ": ",
      if_else(is.na(rows$count), "fewer than 10", label),
      collapse = "; "
    ),
    "."
  )
  ggplot(rows, aes(grade, coalesce(count, 0L))) +
    # a scale in students even when every grade is under 10
    expand_limits(y = 10) +
    geom_col(fill = colours[["School"]], width = 0.7) +
    geom_text(
      aes(label = label),
      vjust = -0.5,
      size = 3.6,
      colour = brand_colour("ink")
    ) +
    scale_y_continuous(
      labels = \(x) format(x, big.mark = ","),
      expand = expansion(mult = c(0, 0.15))
    ) +
    labs(title = str_c("By grade, ", short_year(year)), x = NULL, y = NULL, alt = alt) +
    theme_site()
}

# ---- the blocks

enrolment_block <- function(number, con, years) {
  enrolled <- enrolment_of(con, number)
  by_grade <- grades_of(con, number, years$enrolment_by_grade)
  if (any(!is.na(enrolled$count)) || nrow(by_grade)) {
    cat("\n### Enrolment\n\n::: {layout-ncol=2}\n\n")
    if (any(!is.na(enrolled$count))) show_figure(enrolment_figure(enrolled), 4.6, 3.4)
    cat("\n\n")
    if (nrow(by_grade)) show_figure(grades_figure(by_grade, years$enrolment_by_grade), 4.6, 3.4)
    cat("\n\n:::\n\n")
    source_note("Ministry of Education", str_c(
      "enrolment ", year_range(c(years$enrolment_first, years$enrolment)), " and enrolment by grade ", short_year(years$enrolment_by_grade),
      " (both updated ", source_dates$enrolment_updated, ")"
    ))
  }
}

build_blocks(list(
  `enrolment` = enrolment_block
))
