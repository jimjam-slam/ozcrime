# Tidy the offenders tables read by readabs.R.
#
# Needs the `offenders` list created by readabs.R; that script is sourced
# (downloading the data) only if `offenders` isn't already in the session.

if (!exists("offenders")) {
  source(here::here("data-raw", "readabs.R"))
}

# "... by sex" tables ---------------------------------------------------------

# Tables 2, 5 and 7-14 share a layout. Rows 1-2 are the measure (Number /
# Offender rate) and financial-year headers; each sex block starts with a row
# holding only the sex label in x2, followed by one row per category of the
# row variable (principal offence or age) and a total. "np" (not published)
# and "na" (not applicable) cells become NA. Footnote markers have already
# been removed by read_crime_table().
#
# Returns the long data, with the row labels in column `stub` and passed
# through `relabel()`, and the notes translated to the tidy columns.
tidy_by_sex <- function(raw, stub, header, relabel = identity) {
  measure <- tidyr::fill(
    tibble::tibble(m = unlist(raw[1, -1])),
    m
  )$m
  measure <- ifelse(grepl("^Number", measure), "number", "rate")
  # first year of the financial year, e.g. "2008–09" -> 2008. Converted
  # before pivoting, as some headers use a hyphen rather than an en-dash.
  year <- substr(unlist(raw[2, -1]), 1, 4)
  names(raw) <- c("label", paste(measure, year, sep = "_"))

  body <- raw[-(1:2), ]
  body <- body[seq_len(grep("^Total", body$label) |> max()), ]
  is_sex <- is.na(body$label)
  body$sex <- ifelse(is_sex, body[[2]], NA)
  body <- tidyr::fill(body, sex)[!is_sex, ]

  data <- body |>
    tidyr::pivot_longer(
      -c(sex, label),
      names_to = c(".value", "year"),
      names_sep = "_"
    ) |>
    dplyr::mutate(
      label = relabel(label),
      sex = factor(sex, levels = c("Males", "Females", "Persons")),
      year = as.integer(year),
      number = as.integer(symbol_to_na(number)),
      rate = round(as.numeric(symbol_to_na(rate)), 1)
    ) |>
    dplyr::rename("{stub}" := label)

  list(data = data, notes = tidy_by_sex_notes(raw@notes, stub, header, relabel))
}

symbol_to_na <- function(x) {
  x[x %in% c("np", "na")] <- NA
  x
}

# Note locations in the raw tables are header paths ("Offender rate /
# 2016–17"), row labels ("04 Dangerous/negligent acts", "Total") and sex
# block labels ("Persons"). Translate them to tidy column names and row
# conditions.
tidy_by_sex_notes <- function(notes, stub, header, relabel) {
  year_header <- " / ([0-9]{4})[–-][0-9]{2}$"
  year <- ifelse(
    grepl(year_header, notes$column),
    sub(paste0("^.*", year_header), "\\1", notes$column),
    NA
  )
  tidy <- notes |>
    dplyr::mutate(
      new_column = dplyr::case_when(
        column == header ~ stub,
        startsWith(column, "Number") ~ "number",
        startsWith(column, "Offender rate") ~ "rate"
      ),
      new_row = dplyr::case_when(
        scope == "block" ~ sprintf('sex == "%s"', row),
        scope == "row" ~ sprintf('%s == "%s"', stub, relabel(row)),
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

# Principal offence by sex (Tables 2, 7-14). Some states also have a
# "Fare evasion" row, which has no division code.
tidy_offence_by_sex <- function(raw) {
  out <- tidy_by_sex(raw, "offence", "Principal offence", relabel_offence)
  out$data <- out$data |>
    dplyr::mutate(division = unname(division_codes(raw)[offence])) |>
    dplyr::select(year, sex, division, offence, number, rate)
  out
}

relabel_offence <- function(x) sub("^[0-9]{2} ", "", x)

# Division codes, named by offence, taken from the raw row labels (relabelling
# drops them). Offences without a code, such as "Fare evasion", give NA.
division_codes <- function(raw) {
  labels <- unique(grep("^[0-9]{2} ", raw$x1, value = TRUE))
  setNames(substr(labels, 1, 2), relabel_offence(labels))
}

# Age by sex (Table 5). Only the finest age groups and the total (which
# includes unknown age) are kept: the 10-17 and 18+ subtotals can be
# summed from the groups, and the mean and median ages are dropped.
age_levels <- c(
  "10-14", "15-17", "18-19", "20-24", "25-29", "30-34", "35-39",
  "40-44", "45-49", "50-54", "55-59", "60-64", "65+", "Total"
)
relabel_age <- function(x) {
  x <- sub(" years and over$", "+", x)
  x <- sub(" years$", "", x)
  gsub("–", "-", x)
}
tidy_offenders_age <- function(raw) {
  out <- tidy_by_sex(raw, "age", "Age", relabel_age)
  data <- out$data |>
    dplyr::filter(age %in% age_levels) |>
    dplyr::mutate(age = factor(age, levels = age_levels)) |>
    dplyr::select(year, sex, age, number, rate) |>
    dplyr::arrange(sex, age, year)
  stopifnot(!anyDuplicated(data[c("year", "sex", "age")]))
  dropped <- grepl("^age == ", out$notes$row) &
    !sub('^age == "(.*)"$', "\\1", out$notes$row) %in% age_levels
  if (any(dropped)) {
    stop("Notes refer to dropped age rows: ", toString(out$notes$row[dropped]))
  }
  # "na" was only used in the dropped mean and median rows
  notes <- out$notes |>
    dplyr::filter(!startsWith(text, "na = not applicable")) |>
    dplyr::mutate(scope = note_scope(row, column))
  abs_table(data, title = raw@title, source = raw@source, notes = notes)
}

# Principal offence by age (Tables 3 and 4) ------------------------------------

# Table 3 (counts) and Table 4 (rates) have age groups across the columns,
# under group headers ("10–17 years", "18 years and over"), and a block of
# offence rows per year, each starting with a row holding only the year in
# x2. As for Table 5, only the finest age groups and the total are kept.
tidy_offence_by_age <- function(raw, value) {
  division <- division_codes(raw)
  ages <- relabel_age(unlist(raw[2, -1]))
  names(raw) <- c("label", ifelse(is.na(ages), paste0("drop", seq_along(ages)), ages))
  body <- raw[-(1:2), ]
  is_year <- is.na(body$label)
  body$year <- ifelse(is_year, substr(body[[2]], 1, 4), NA)
  body <- tidyr::fill(body, year)[!is_year, ]

  data <- body |>
    dplyr::select(year, label, dplyr::any_of(age_levels)) |>
    tidyr::pivot_longer(-c(year, label), names_to = "age", values_to = value) |>
    dplyr::mutate(
      year = as.integer(year),
      offence = relabel_offence(label),
      division = unname(division[offence]),
      age = factor(age, levels = age_levels)
    ) |>
    dplyr::select(year, age, division, offence, dplyr::all_of(value))
  list(data = data, notes = tidy_offence_by_age_notes(raw@notes, value))
}

# Note locations: "Principal offence" (the stub header), age header paths
# ("18 years and over / Total"), offence row labels and year block labels.
# Unlettered table notes in the rates table describe the rates.
tidy_offence_by_age_notes <- function(notes, value) {
  age <- relabel_age(sub("^.* / ", "", notes$column))
  tidy <- notes |>
    dplyr::mutate(
      new_column = dplyr::case_when(
        column == "Principal offence" ~ "offence",
        value == "rate" & scope == "table" & startsWith(text, "Rate per") ~ "rate"
      ),
      new_row = dplyr::case_when(
        scope == "row" ~ sprintf('offence == "%s"', relabel_offence(row)),
        scope == "block" ~ paste("year ==", substr(row, 1, 4)),
        scope == "column" & is.na(new_column) & age %in% age_levels ~
          sprintf('age == "%s"', age)
      )
    )
  untranslated <- tidy$scope != "table" & is.na(tidy$new_row) & is.na(tidy$new_column)
  if (any(untranslated)) {
    stop("Untranslated (or dropped) note locations: ", toString(unique(tidy$id[untranslated])))
  }
  tidy |>
    dplyr::mutate(row = new_row, column = new_column) |>
    dplyr::select(id, text, row, column)
}

tidy_offenders_age_offence <- function(counts, rates) {
  n <- tidy_offence_by_age(counts, "number")
  r <- tidy_offence_by_age(rates, "rate")
  keys <- c("year", "age", "division", "offence")
  stopifnot(
    !anyDuplicated(n$data[keys]),
    nrow(n$data) == nrow(r$data),
    nrow(dplyr::anti_join(n$data, r$data, by = keys)) == 0
  )
  data <- dplyr::inner_join(n$data, r$data, by = keys) |>
    dplyr::mutate(
      number = as.integer(number),
      rate = round(as.numeric(rate), 1)
    ) |>
    dplyr::arrange(age, division, offence, year)
  # Both tables have the same lettered notes
  notes <- dplyr::bind_rows(n$notes, r$notes) |>
    dplyr::distinct() |>
    dplyr::mutate(scope = note_scope(row, column)) |>
    dplyr::select(id, text, scope, row, column)
  abs_table(
    data,
    title = "Tables 3-4 Offenders and offender rate, Principal offence by age, 2023–24 to 2024–25",
    source = counts@source,
    notes = notes
  )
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
# once, with the letter used in the first (NSW) table; the rest are restricted
# to their state by adding `state == "..."` to the row condition. Footnote
# letters are reused between tables, so state-specific ids are prefixed with
# the state abbreviation ("Vic-d"); unlettered ones get the abbreviation alone.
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
      common_id = id[!is.na(id)][1],
      .by = c(text, row, column)
    )
  common <- notes |>
    dplyr::filter(common) |>
    dplyr::distinct(id = common_id, text, row, column)
  specific <- notes |>
    dplyr::filter(!common) |>
    dplyr::mutate(
      abbrev = state_abbrev[state],
      id = dplyr::if_else(is.na(id), abbrev, paste0(abbrev, "-", id)),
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
state_abbrev <- setNames(c("NSW", "Vic", "Qld", "SA", "WA", "Tas", "NT", "ACT"), states)
state_tables <- offenders[paste("Table", 7:14)]
stopifnot(purrr::map_lgl(seq_along(states), \(i) grepl(states[i], state_tables[[i]]@title)))

offenders_age <- tidy_offenders_age(offenders[["Table 5"]])
offenders_age_offence <- tidy_offenders_age_offence(
  offenders[["Table 3"]],
  offenders[["Table 4"]]
)

# Save as `offenders`; local() avoids overwriting the raw `offenders` list
local({
  offenders <- tidy_offenders_by_state(state_tables, states)
  usethis::use_data(offenders, offenders_age, offenders_age_offence, overwrite = TRUE)
})
