# Tidy the offenders tables read by readabs.R.
#
# Needs the `offenders` list created by readabs.R; that script is sourced
# (downloading the data) only if `offenders` isn't already in the session.

if (!exists("offenders")) {
  source(here::here("data-raw", "readabs.R"))
}

# Offenders Table 2: offenders by principal offence and sex, Australia.
# Rows 1-2 are the measure (Number / Offender rate) and financial-year
# headers; each sex block starts with a row holding only the sex label in x2,
# followed by one row per ANZSOC division plus a total. Footnote markers have
# already been removed by read_crime_table(); the notes are carried over with
# their locations translated to the tidy columns.
tidy_offenders_table2 <- function(raw) {
  measure <- tidyr::fill(
    tibble::tibble(m = unlist(raw[1, -1])),
    m
  )$m
  measure <- ifelse(grepl("^Number", measure), "number", "rate")
  year <- unlist(raw[2, -1])
  names(raw) <- c("offence", paste(measure, year, sep = "_"))

  body <- raw[-(1:2), ]
  body <- body[seq_len(grep("^Total", body$offence) |> max()), ]
  is_sex <- is.na(body$offence)
  body$sex <- ifelse(is_sex, body[[2]], NA)
  body <- tidyr::fill(body, sex)[!is_sex, ]

  tidy <- body |>
    tidyr::pivot_longer(
      -c(sex, offence),
      names_to = c(".value", "year"),
      names_sep = "_"
    ) |>
    dplyr::mutate(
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

  abs_table(
    tidy,
    title = raw@title,
    source = raw@source,
    notes = tidy_offenders_table2_notes(raw@notes)
  )
}

# Note locations in the raw Table 2 are header paths ("Offender rate /
# 2016–17"), row labels ("04 Dangerous or negligent acts ...", "Total") and
# sex block labels ("Persons"). Translate them to tidy column names and row
# conditions.
tidy_offenders_table2_notes <- function(notes) {
  year <- ifelse(
    grepl(" / [0-9]{4}–[0-9]{2}$", notes$column),
    sub("^.* / ([0-9]{4})–[0-9]{2}$", "\\1", notes$column),
    NA
  )
  tidy <- notes |>
    dplyr::mutate(
      new_column = dplyr::case_when(
        column == "Principal offence" ~ "offence",
        startsWith(column, "Number") ~ "number",
        startsWith(column, "Offender rate") ~ "rate"
      ),
      new_row = dplyr::case_when(
        scope == "block" ~ sprintf('sex == "%s"', row),
        scope == "row" ~ sprintf('offence == "%s"', sub("^[0-9]{2} ", "", row)),
        !is.na(year) ~ paste("year ==", year)
      )
    )
  untranslated <- tidy$scope != "table" & is.na(tidy$new_row) & is.na(tidy$new_column)
  if (any(untranslated)) {
    stop("Untranslated note locations in Table 2: ", toString(unique(tidy$id[untranslated])))
  }
  tidy |>
    dplyr::mutate(
      row = new_row,
      column = new_column,
      scope = dplyr::case_when(
        !is.na(row) & !is.na(column) ~ "cell",
        !is.na(row) ~ "row",
        !is.na(column) ~ "column",
        .default = "table"
      )
    ) |>
    dplyr::select(id, text, scope, row, column) |>
    dplyr::distinct()
}

offenders <- tidy_offenders_table2(offenders[["Table 2"]])

usethis::use_data(offenders, overwrite = TRUE)
