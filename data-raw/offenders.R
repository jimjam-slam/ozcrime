# Tidy the offenders tables read by readabs.R.
#
# Needs the `offenders` list created by readabs.R; that script is sourced
# (downloading the data) only if `offenders` isn't already in the session.

if (!exists("offenders")) {
  source(here::here("data-raw", "readabs.R"))
}

# "Principal offence by sex" tables ------------------------------------------

# Tables 7-14 (one per state or territory) share the layout of Table 2.
# Rows 1-2 are the measure (Number / Offender rate) and financial-year
# headers; each sex block starts with a row holding only the sex label in x2,
# followed by one row per ANZSOC division (plus "Fare evasion" in some
# states) and a total. "np" (not published) cells become NA. Footnote markers
# have already been removed by read_crime_table(); the notes are translated
# to the tidy columns.
tidy_offence_by_sex <- function(raw) {
  measure <- tidyr::fill(
    tibble::tibble(m = unlist(raw[1, -1])),
    m
  )$m
  measure <- ifelse(grepl("^Number", measure), "number", "rate")
  # first year of the financial year, e.g. "2008–09" -> 2008. Converted
  # before pivoting, as some headers use a hyphen rather than an en-dash.
  year <- substr(unlist(raw[2, -1]), 1, 4)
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
      year = as.integer(year),
      number = as.integer(dplyr::na_if(number, "np")),
      rate = round(as.numeric(dplyr::na_if(rate, "np")), 1)
    ) |>
    dplyr::select(year, sex, division, offence, number, rate)

  list(data = tidy, notes = tidy_offence_by_sex_notes(raw@notes))
}

# Note locations in the raw tables are header paths ("Offender rate /
# 2016–17"), row labels ("04 Dangerous/negligent acts", "Total") and sex
# block labels ("Persons"). Translate them to tidy column names and row
# conditions.
tidy_offence_by_sex_notes <- function(notes) {
  year_header <- " / ([0-9]{4})[–-][0-9]{2}$"
  year <- ifelse(
    grepl(year_header, notes$column),
    sub(paste0("^.*", year_header), "\\1", notes$column),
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
    stop("Untranslated note locations: ", toString(unique(tidy$id[untranslated])))
  }
  tidy |>
    dplyr::mutate(row = new_row, column = new_column) |>
    dplyr::select(id, text, scope, row, column) |>
    dplyr::distinct()
}

# Scope from the tidy row condition and column
note_scope <- function(row, column) {
  dplyr::case_when(
    !is.na(row) & !is.na(column) ~ "cell",
    !is.na(row) ~ "row",
    !is.na(column) ~ "column",
    .default = "table"
  )
}

# Stack the state tables ------------------------------------------------------

# Notes found (with the same text and location) in every state table are kept
# once; the rest are restricted to their state by adding `state == "..."` to
# the row condition. Footnote letters differ between tables, so a merged note
# keeps its id only if it is the same in all of them.
tidy_offenders_by_state <- function(tables, states) {
  tidied <- purrr::map(tables, tidy_offence_by_sex)
  data <- purrr::map2(tidied, states, \(t, s) dplyr::mutate(t$data, state = s)) |>
    dplyr::bind_rows() |>
    dplyr::mutate(state = factor(state, levels = states)) |>
    dplyr::select(year, state, sex, division, offence, number, rate) |>
    dplyr::arrange(state, sex, division, offence, year)
  stopifnot(!anyDuplicated(data[c("year", "state", "sex", "offence")]))

  notes <- purrr::map2(tidied, states, \(t, s) dplyr::mutate(t$notes, state = s)) |>
    dplyr::bind_rows() |>
    dplyr::mutate(
      common = dplyr::n_distinct(state) == length(states),
      id = if (dplyr::n_distinct(id) == 1) id else NA_character_,
      .by = c(text, row, column)
    )
  common <- notes |>
    dplyr::filter(common) |>
    dplyr::distinct(id, text, row, column)
  specific <- notes |>
    dplyr::filter(!common) |>
    dplyr::mutate(
      state_cond = sprintf('state == "%s"', state),
      row = dplyr::if_else(is.na(row), state_cond, paste(state_cond, "&", row))
    ) |>
    dplyr::select(id, text, row, column)
  notes <- dplyr::bind_rows(common, specific) |>
    dplyr::mutate(scope = note_scope(row, column)) |>
    dplyr::select(id, text, scope, row, column)

  abs_table(
    data,
    title = "Tables 7-14 Offenders, Principal offence by sex, states and territories, 2008–09 to 2024–25",
    source = tables[[1]]@source,
    notes = notes
  )
}

states <- c(
  "New South Wales",
  "Victoria",
  "Queensland",
  "South Australia",
  "Western Australia",
  "Tasmania",
  "Northern Territory",
  "Australian Capital Territory"
)
state_tables <- offenders[paste("Table", 7:14)]
stopifnot(purrr::map_lgl(seq_along(states), \(i) grepl(states[i], state_tables[[i]]@title)))

# Save as `offenders`; local() avoids overwriting the raw `offenders` list
local({
  offenders <- tidy_offenders_by_state(state_tables, states)
  usethis::use_data(offenders, overwrite = TRUE)
})
