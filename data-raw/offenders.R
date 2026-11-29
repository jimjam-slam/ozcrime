# Tidy the offenders tables read by readabs.R.
#
# Needs the `offenders` list created by readabs.R; that script is sourced
# (downloading the data) only if `offenders` isn't already in the session.

if (!exists("offenders")) {
  source(here::here("data-raw", "readabs.R"))
}

# Remove footnote markers such as "(b)(c)" or " (e)" from labels
strip_notes <- function(x) {
  trimws(gsub("\\s*\\([a-z]\\)", "", x))
}

# Offenders Table 2: offenders by principal offence and sex, Australia.
# Rows 1-2 are the measure (Number / Offender rate) and financial-year
# headers; each sex block starts with a row holding only the sex label in x2,
# followed by one row per ANZSOC division plus a total; footnotes follow.
tidy_offenders_table2 <- function(raw) {
  measure <- tidyr::fill(
    tibble::tibble(m = unlist(raw[1, -1])),
    m
  )$m
  measure <- ifelse(grepl("^Number", measure), "number", "rate")
  year <- strip_notes(unlist(raw[2, -1]))
  names(raw) <- c("offence", paste(measure, year, sep = "_"))

  body <- raw[-(1:2), ]
  body <- body[seq_len(grep("^Total", body$offence) |> max()), ]
  is_sex <- is.na(body$offence)
  body$sex <- ifelse(is_sex, strip_notes(body[[2]]), NA)
  body <- tidyr::fill(body, sex)[!is_sex, ]

  body |>
    tidyr::pivot_longer(
      -c(sex, offence),
      names_to = c(".value", "year"),
      names_sep = "_"
    ) |>
    dplyr::mutate(
      offence = strip_notes(offence),
      division = dplyr::if_else(
        grepl("^[0-9]{2} ", offence),
        substr(offence, 1, 2),
        NA_character_
      ),
      offence = sub("^[0-9]{2} ", "", offence),
      sex = factor(sex, levels = c("Males", "Females", "Persons")),
      # first year of the financial year, e.g. "2008–09" -> 2008
      year = as.integer(substr(year, 1, 4)),
      number = as.integer(number),
      rate = round(as.numeric(rate), 1)
    ) |>
    dplyr::select(year, sex, division, offence, number, rate) |>
    dplyr::arrange(sex, division, year)
}

offenders <- tidy_offenders_table2(offenders[["Table 2"]])

usethis::use_data(offenders, overwrite = TRUE)
