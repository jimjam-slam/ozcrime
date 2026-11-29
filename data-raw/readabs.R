# Download and read all data cubes from the ABS Recorded Crime releases:
#   Victims, 2025
#   https://www.abs.gov.au/statistics/people/crime-and-justice/recorded-crime-victims/2025#data-downloads
#   Offenders, 2024-25
#   https://www.abs.gov.au/statistics/people/crime-and-justice/recorded-crime-offenders/2024-25#data-downloads
#
# The files are data cubes (not ABS time-series spreadsheets), so readabs is
# used to find and download them, and readxl to read the sheets.

# The abs_table class is defined in the package
pkgload::load_all(here::here(), quiet = TRUE)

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

# Footnote markers --------------------------------------------------------

# Markers are lower-case letters in brackets appended to labels, e.g.
# "Principal offence(b)(c)" or "Sexual assault (l)". Only letters that have a
# footnote in the same table count as markers.

marker_id <- "[a-z]{1,2}"

find_markers <- function(x, ids) {
  found <- regmatches(x, gregexpr(paste0("\\(", marker_id, "\\)"), x))
  lapply(found, \(m) intersect(gsub("[()]", "", m), ids))
}

strip_markers <- function(x, ids) {
  if (length(ids) == 0) {
    return(x)
  }
  pattern <- paste0("\\s*\\((", paste(ids, collapse = "|"), ")\\)")
  trimws(gsub(pattern, "", x))
}

# Header path of each column: the column-group labels above it joined with
# " / ", e.g. "Offender rate / 2016–17". Group labels are in the first cell
# of merged ranges, so they are filled to the right.
header_paths <- function(header) {
  for (i in seq_len(nrow(header) - 1)) {
    header[i, ] <- vctrs::vec_fill_missing(header[i, ])
  }
  paths <- header
  for (i in seq_len(nrow(header))) {
    paths[i, ] <- apply(header[seq_len(i), , drop = FALSE], 2, \(v) {
      paste(na.omit(v), collapse = " / ")
    })
  }
  paths
}

# Where each marker appears in the table body (m, without the footer).
# The stub header (the label of the row-label column, e.g. "Principal
# offence") is the first row with column 1 filled; rows above it are
# column-group headers. In the body, a row with a single filled cell labels
# the block of rows below it (e.g. "Persons", "2023–24", "New South Wales").
locate_markers <- function(m, title, ids) {
  stub <- which(!is.na(m[, 1]))[1]
  labels <- strip_markers(m, ids)
  paths <- header_paths(labels[seq_len(stub), -1, drop = FALSE])
  markers <- find_markers(m, ids)
  cells <- which(lengths(markers) > 0)
  locs <- map(cells, \(k) {
    r <- row(m)[k]
    c <- col(m)[k]
    label <- labels[r, c]
    loc <- if (r <= stub) {
      c("column", NA, if (c == 1) label else paths[r, c - 1])
    } else if (sum(!is.na(m[r, ])) == 1) {
      c("block", label, NA)
    } else if (c == 1) {
      c("row", label, NA)
    } else {
      c("cell", labels[r, 1], paths[stub, c - 1])
    }
    tibble::tibble(
      id = markers[[k]],
      scope = loc[1],
      row = loc[2],
      column = loc[3]
    )
  })
  title_ids <- find_markers(title, ids)[[1]]
  dplyr::bind_rows(
    tibble::tibble(id = title_ids, scope = "table"),
    locs
  )
}

# Read one "Table N" sheet ---------------------------------------------------

# Each sheet starts with an accessibility note, (sometimes) an "Australian
# Bureau of Statistics" line, the table title and the release name, followed
# by multi-row headers, the body, footnotes and a copyright line. Layouts
# differ between tables, so each sheet is read as raw text with no column
# names; tidying is done table by table later.
#
# The result is an abs_table: the header rows and body, with footnote
# markers removed from the labels, and the footnotes in @notes. Here the
# note locations are in terms of the raw sheet: `row` is the row (or block)
# label and `column` the header path. Tidying translates them into
# conditions on the tidy columns.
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
  release <- raw[[1]][title_row + 1]
  # drop everything up to and including the release name below the title
  raw <- raw[-seq_len(title_row + 1), ]
  # drop fully empty rows and columns (some sheets are formatted to col XFD)
  raw <- raw[rowSums(!is.na(raw)) > 0, colSums(!is.na(raw)) > 0]
  m <- unname(as.matrix(raw))

  # The footer runs from after the last row with values outside column 1 to
  # the copyright line (which sometimes holds a stray value).
  rows <- seq_len(nrow(m))
  copyright <- c(grep("^\u00a9", m[, 1]), nrow(m) + 1)[1]
  last <- max(which(rowSums(!is.na(m[, -1, drop = FALSE])) > 0 & rows < copyright))
  footer <- m[rows > last & rows < copyright, 1]
  footer <- footer[!is.na(footer) & footer != "Footnotes"]
  m <- m[seq_len(last), , drop = FALSE]

  lead <- paste0("^\\((", marker_id, ")\\)")
  labelled <- grepl(lead, footer)
  footnotes <- tibble::tibble(
    id = ifelse(labelled, sub(paste0(lead, ".*"), "\\1", footer), NA),
    text = trimws(sub(lead, "", footer))
  )
  marked <- footnotes$id[labelled]
  ids <- unique(marked)
  # The ABS sometimes reuses a letter (e.g. two "(c)" footnotes in offenders
  # Table 35); both texts are then attached to every marker with that letter.
  dups <- unique(marked[duplicated(marked)])
  if (length(dups) > 0) {
    warning(
      basename(file), " ", sheet, ": footnote ids used more than once: ",
      toString(dups), call. = FALSE
    )
  }

  # One row per footnote location; footnotes without a marker in the table
  # apply to the whole table.
  locs <- locate_markers(m, title, ids)
  notes <- footnotes |>
    dplyr::left_join(locs, by = "id", relationship = "many-to-many") |>
    dplyr::mutate(scope = dplyr::coalesce(scope, "table")) |>
    dplyr::distinct()

  m[] <- strip_markers(m, ids)
  colnames(m) <- paste0("x", seq_len(ncol(m)))
  abs_table(
    tibble::as_tibble(m),
    title = strip_markers(title, ids),
    source = paste0(release, " (", basename(file), ")"),
    notes = notes
  )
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
  titles <- map_chr(tables, \(t) t@title)
  set_names(tables, regmatches(titles, regexpr("^.*?Table [0-9]+", titles, perl = TRUE)))
}

index_release <- function(tables) {
  tibble::tibble(
    table = names(tables),
    title = map_chr(tables, \(t) t@title),
    source = map_chr(tables, \(t) t@source),
    notes = map_int(tables, \(t) nrow(t@notes)),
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
