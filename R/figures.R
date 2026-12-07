# The figures of a school's page (ggplot2; R/block_setup.R draws them as SVG). One look for all of them: few lines, the values
# written on the figure, the Highcharts theme (theme_site()).

suppressPackageStartupMessages({
  library(ggplot2)
  library(tidyr)
  library(forcats)
  library(purrr)
})

# Lines and points at least 3:1 against white (WCAG 2.2, 1.4.11), and a shape each, so that colour is not the only difference.
colours <- brand_colours(c(School = "school", Board = "board", Province = "province"))
shapes <- c(School = 16, Board = 17, Province = 15)
# thin lines beside the school's: the board's in a colour that the navy and the grey do not look like
line_colours <- brand_colours(c(School = "school", Board = "board-line", Province = "province"))

# Text written on a fill: dark or white, whichever has the higher contrast (WCAG 2.2, 1.4.3).
luminance <- function(hex) {
  rgb <- grDevices::col2rgb(hex) / 255
  linear <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
  drop(c(0.2126, 0.7152, 0.0722) %*% linear)
}
ink <- function(fill) {
  l <- luminance(fill)
  if_else(
    (l + 0.05) / (luminance(brand_colour("ink")) + 0.05) > 1.05 / (l + 0.05),
    brand_colour("ink"),
    brand_colour("paper")
  )
}

# The height that keeps bars and rows the same thickness whatever their number: a fixed part (title, legend, axis) and a part per row.
rows_height <- function(n, fixed = 1.6, per_row = 0.55) fixed + per_row * n
# A figure's text alternative (its alt attribute): what it shows, with every value written in it.
values_text <- function(labels, values) {
  str_c(
    str_c(labels, " ", coalesce(pct(values), "not reported")),
    collapse = "; "
  )
}

# The Highcharts look (ggthemes::theme_hc()), with the site's labels: bold panel titles, the legend on top, no legend title.
# Figures are 5 inches wide with 14-point text, so that on a phone (about 340 pixels wide) the text stays about 11 pixels high.
# Each figure shows one subject, never panels side by side.
theme_site <- function() {
  ggthemes::theme_hc(base_size = 14) +
    theme(
      strip.text = element_text(face = "bold", hjust = 0),
      legend.position = "top",
      legend.title = element_blank(),
      plot.title.position = "plot"
    )
}

# The school year that ends in `year`, as "2024-25".
season <- function(year) str_c(year - 1, "-", str_sub(year, 3))
# The school's share of each demographic, with the province's: two dots per row, the school's value written beside its dot.
demographics_figure <- function(rows, wrap = 24) {
  long <- rows |>
    pivot_longer(c(school, ontario), names_to = "who", values_to = "percent") |>
    mutate(
      who = factor(
        if_else(who == "school", "School", "Province"),
        names(colours)
      )
    ) |>
    filter(!is.na(percent)) |>
    # the school's points on top
    arrange(desc(who)) |>
    mutate(label = fct_relabel(label, \(x) str_wrap(x, wrap)))
  alt <- str_c(
    "Dot chart: the share of the school's students with each characteristic",
    if (any(long$who == "Province")) ", beside the province's",
    ". ",
    str_c(
      map_chr(levels(droplevels(long$label)), \(l) {
        at <- filter(long, label == l)
        str_c(
          str_replace_all(l, "\n", " "),
          ": ",
          values_text(as.character(at$who), at$percent)
        )
      }),
      collapse = ". "
    ),
    "."
  )
  ggplot(long, aes(percent, label, colour = who, shape = who)) +
    geom_line(aes(group = label), colour = brand_colour("track"), linewidth = 1.5) +
    geom_point(size = 3) +
    geom_text(
      data = filter(long, who == "School"),
      aes(label = pct(percent)),
      vjust = -1,
      size = 4,
      show.legend = FALSE
    ) +
    scale_colour_manual(values = colours[c("School", "Province")]) +
    scale_shape_manual(values = shapes[c("School", "Province")]) +
    # room before 0% and past 100% for a value written there, and no clipping
    scale_x_continuous(
      limits = c(0, 100),
      labels = \(x) str_c(x, "%"),
      expand = expansion(mult = c(0.08, 0.1))
    ) +
    coord_cartesian(clip = "off") +
    labs(x = NULL, y = NULL, alt = alt) +
    theme_site() +
    theme(
      panel.grid.major.x = element_line(colour = brand_colour("grid"), linewidth = 0.3),
      panel.grid.major.y = element_blank()
    )
}

# A ramp of blues over the answers given, light to dark: no answer is coloured as good or bad.
blues <- function(labels, given) {
  present <- names(labels)[names(labels) %in% given]
  set_names(
    colorRampPalette(brand_colours(str_c("ramp-", 1:5)))(length(present)),
    present
  )
}
