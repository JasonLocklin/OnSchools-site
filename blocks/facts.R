# The school's facts (the Ministry's directory, French programs, SHSM, child care), their sources, and the school's own pages at the
# publishers for "Using this data" (_sources.qmd).
# Blocks: facts, facts-source, sources. Rscript blocks/facts.R (README.md, Building)

source("R/block_setup.R")
suppressPackageStartupMessages({
  library(gt)
  library(purrr)
})

# The French as a second language programs the school offers (the list's year is source_dates$french_programs), in words
# ("Core, Immersion"), or NA when it is not on the list.
french_of <- function(con, number) {
  offered <- tbl(con, "school_directory") |>
    filter(school_number == !!number) |>
    select(starts_with("offers_fsl_")) |>
    collect()
  if (!nrow(offered) || is.na(offered$offers_fsl_core)) {
    return(NA_character_)
  }
  shown <- str_remove(names(offered)[unlist(offered[1, ]) %in% 1 & names(offered) != "offers_fsl_na_reason"], "^offers_fsl_")
  if (length(shown)) {
    str_c(str_to_sentence(sort(shown)), collapse = ", ")
  } else {
    "None"
  }
}

# A school's website as a Markdown link. The Ministry's addresses have "http://", a mistyped one ("hhttps://", "ttps://") or none.
web_link <- function(address) {
  scheme <- if (str_detect(coalesce(address, ""), "^[a-z]*ps:")) {
    "https://"
  } else {
    "http://"
  }
  url <- URLencode(str_c(scheme, str_remove(address, "^[a-z]*:/+")))
  if (is.na(address)) NA else str_c("[", address, "](<", url, ">)")
}

# The school's Specialist High Skills Major programs in `year`, their sectors in one line, or NA when it has none.
shsm_of <- function(con, number, year) {
  sectors <- tbl(con, "shsm_programs") |>
    filter(school_number == !!number, school_year == !!year) |>
    pull(sector)
  if (length(sectors)) str_c(sort(sectors), collapse = ", ") else NA_character_
}

# The active licensed child-care sites in the school's building (the Ministry's list, same address), with what they offer, or NA if none.
child_care_of <- function(con, number) {
  sites <- tbl(con, "school_child_care") |>
    filter(school_number == !!number, licence_status == "active") |>
    select(site_name, starts_with("offers_")) |>
    collect() |>
    distinct()
  if (!nrow(sites)) {
    return(NA_character_)
  }
  options <- c(
    offers_full_day = "full day", offers_half_day = "half day", offers_extended_hours = "extended hours",
    offers_flexible_hours = "flexible hours", offers_before_school = "before school", offers_after_school = "after school",
    offers_overnight = "overnight", offers_weekend = "weekend"
  )
  sites$program_options <- map_chr(seq_len(nrow(sites)), \(i) str_c(options[unlist(sites[i, names(options)]) %in% 1], collapse = ", "))
  # the list is in title case, which also capitalizes the s of a possessive
  name <- str_replace_all(sites$site_name, "(['’])S\\b", "\\1s")
  str_c(
    if_else(sites$program_options == "", name, str_c(name, " (", sites$program_options, ")")),
    collapse = "; "
  )
}

# ---- the blocks

facts_block <- function(number, con, years) {
  school <- school_info(con, number, years$enrolment)
  grades <- if (isTRUE(str_starts(school$grade_range, "JK|SK"))) {
    str_replace(school$grade_range, "-", " to Grade ")
  } else {
    str_c("Grades ", school$grade_range)
  }
  # A row without a value is left out (an absent child-care site may be at a different address, so "none" is never claimed).
  shsm <- shsm_of(con, number, years$shsm)
  care <- child_care_of(con, number)
  facts <- tribble(
    ~Item, ~Value,
    "Level", words(school$school_level),
    "Grades", grades,
    "School system", str_c(words(school$school_language), " ", words(school$school_type)),
    str_c("Enrolment (", short_year(years$enrolment), ", rounded)"),
    if (is.na(school$enrolment)) NA else format(school$enrolment, big.mark = ","),
    str_c("French programs (", short_year(source_dates$french_programs), ")"), french_of(con, number),
    str_c("Specialist High Skills Major (", short_year(years$shsm), ")"), shsm,
    str_c("Licensed child care in the building (", format(years$child_care_as_of, "%B %Y"), ")"), care,
    "School board", if (is.na(school$board_number)) NA else str_c("[", school$board_name, "](../boards/", school$board_number, ".html)"),
    "Address", str_c(school$street, ", ", school$city, " ", school$postal_code),
    "Phone", school$phone,
    "Website", web_link(school$school_website)
  )
  table <- facts |>
    filter(!is.na(Value)) |>
    # the items are row headers and the values have a visible column heading, so every cell has a header (WCAG 2.2, 1.3.1)
    gt(rowname_col = "Item") |>
    # the board's name links to its page, the website to the school's (Markdown)
    fmt_markdown(Value, rows = Item %in% c("School board", "Website")) |>
    cols_width(Item ~ pct(45)) |>
    cols_label(Value = "Details")
  # as knitr prints a chunk's value
  cat("\n\n::: {.cell}\n\n::: {.cell-output-display}\n\n", knitr::knit_print(table), "\n\n:::\n\n:::\n\n", sep = "")
}

facts_source_block <- function(number, con, years) {
  shsm <- shsm_of(con, number, years$shsm)
  care <- child_care_of(con, number)
  source_note(
    "Ministry of Education",
    str_c(
      "school information ", short_year(years$school_information), " (extracted ", long_date(years$directory_as_of), "); French programs ",
      short_year(source_dates$french_programs),
      if (!is.na(shsm)) str_c("; Specialist High Skills Major ", short_year(years$shsm)),
      if (!is.na(care)) str_c("; licensed child care, ", long_date(years$child_care_as_of))
    )
  )
}

# A school without an EQAO number, or with no results, has no EQAO page.
sources_block <- function(number, con, years) {
  school <- school_info(con, number, years$enrolment)
  results <- achievement(con, number)
  has_eqao <- nrow(results) > 0 && school$school_number != "none"
  # EQAO's pages take its own spelling of the number, without a leading zero
  eqao_page <- str_c(
    "https://www.eqao.com/results/?orgType=S&mident=", str_remove(school$school_number, "^0+"), "&yearnum=", max(results$year, -Inf)
  )
  finder_page <- str_c("https://www.ontario.ca/locations/schools/", number, "/")
  cat(
    "**This school at the source**\n\n",
    # each link its own paragraph
    if (has_eqao) str_c("- [EQAO: ", school$school_name, "](", eqao_page, ")\n\n") else "",
    "- [School Information Finder: ", school$school_name, "](", finder_page, ") (Ontario Ministry of Education)",
    sep = ""
  )
}

build_blocks(list(
  `facts` = facts_block,
  `facts-source` = facts_source_block,
  `sources` = sources_block
))
