# Download and read all data cubes from the ABS Recorded Crime releases:
#   Victims, 2025
#   https://www.abs.gov.au/statistics/people/crime-and-justice/recorded-crime-victims/2025#data-downloads
#   Offenders, 2024-25
#   https://www.abs.gov.au/statistics/people/crime-and-justice/recorded-crime-offenders/2024-25#data-downloads
#
# The files are data cubes (not ABS time-series spreadsheets), so readabs is
# used to find and download them, and readxl to read the sheets.

library(readabs)
library(readxl)
library(purrr)

# Download every file listed on the latest release page of a catalogue -------

download_release <- function(catalogue, path) {
  dir.create(path, showWarnings = FALSE, recursive = TRUE)
  files <- show_available_files(catalogue)
  local_files <- map_chr(files$file, \(cube) {
    dest <- download_abs_data_cube(catalogue, cube = cube, path = path)
    # readabs keeps the URL-encoded name; store under the readable name
    pretty <- file.path(path, utils::URLdecode(basename(dest)))
    file.rename(dest, pretty)
    pretty
  })
  set_names(local_files, files$label)
}

# Read one "Table N" sheet ---------------------------------------------------

# Each sheet starts with an accessibility note, (sometimes) an "Australian
# Bureau of Statistics" line, the table title and the release name, followed
# by multi-row headers, the body and footnotes. Layouts differ between tables,
# so each sheet is read as raw text with no column names; tidying is done
# table by table later.
read_crime_table <- function(file, sheet) {
  raw <- read_excel(
    file,
    sheet = sheet,
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  )
  title_row <- grep("Table [0-9]+", head(raw[[1]], 5))[1]
  title <- raw[[1]][title_row]
  # drop everything up to and including the release name below the title
  raw <- raw[-seq_len(title_row + 1), ]
  # drop fully empty rows and columns (some sheets are formatted to col XFD)
  raw <- raw[rowSums(!is.na(raw)) > 0, colSums(!is.na(raw)) > 0]
  names(raw) <- paste0("x", seq_along(raw))
  attr(raw, "title") <- title
  attr(raw, "file") <- basename(file)
  raw
}

# Read all tables in a release -----------------------------------------------

# Tables are named from their titles ("Table 1", ..., or "ANZSOC 2023 Table 1"
# in the offenders release, whose numbering restarts in file 7).
read_release <- function(local_files) {
  data_files <- local_files[!grepl("^Guide", names(local_files))]
  tables <- data_files |>
    map(\(file) {
      sheets <- grep("^Table [0-9]+$", excel_sheets(file), value = TRUE)
      map(sheets, \(s) read_crime_table(file, s))
    }) |>
    list_flatten()
  titles <- map_chr(tables, attr, "title")
  set_names(tables, regmatches(titles, regexpr("^.*?Table [0-9]+", titles, perl = TRUE)))
}

index_release <- function(tables) {
  tibble::tibble(
    table = names(tables),
    title = map_chr(tables, attr, "title"),
    file = map_chr(tables, attr, "file"),
    rows = map_int(tables, nrow),
    cols = map_int(tables, ncol)
  )
}

# Victims --------------------------------------------------------------------

victims <- download_release(
  "recorded-crime-victims",
  here::here("data-raw", "victims")
) |>
  read_release()
victims_index <- index_release(victims)

# Offenders ------------------------------------------------------------------

offenders <- download_release(
  "recorded-crime-offenders",
  here::here("data-raw", "offenders")
) |>
  read_release()
offenders_index <- index_release(offenders)
