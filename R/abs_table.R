# S7 wrapper for tibbles. The full S3 class vector is needed for dplyr and
# tibble methods to be found.
class_tbl <- S7::new_S3_class(
  c("tbl_df", "tbl", "data.frame"),
  constructor = function(.data = tibble::tibble()) tibble::new_tibble(.data)
)

notes_cols <- c("id", "text", "scope", "row", "column")
notes_scopes <- c("table", "column", "row", "block", "cell")

empty_notes <- function() {
  tibble::tibble(
    id = character(),
    text = character(),
    scope = character(),
    row = character(),
    column = character()
  )
}

#' ABS table with footnotes
#'
#' A tibble holding data from an ABS table, together with the table's title,
#' its source and its footnotes. Footnotes keep the location of their
#' markers in the original table, so it is clear which rows and columns
#' each one applies to.
#'
#' @param .data A data frame.
#' @param title Title of the source table.
#' @param source Publication (and data cube) the table comes from.
#' @param notes A data frame of footnotes with one row per location, and
#'   columns:
#'   \describe{
#'     \item{id}{Footnote marker, e.g. `"a"`; `NA` for notes that apply to
#'       the whole table without a marker.}
#'     \item{text}{Text of the footnote.}
#'     \item{scope}{Where the note applies: `"table"`, `"column"`, `"row"`,
#'       `"block"` (a group of rows) or `"cell"` (rows within a column).}
#'     \item{row}{Rows the note applies to, as an R condition such as
#'       `sex == "Persons"`; `NA` if it applies to all rows.}
#'     \item{column}{Column the note applies to; `NA` if it applies to all
#'       columns.}
#'   }
#'
#' @return An object of class `ozcrime::abs_table`, which is also a tibble.
#'   Its properties are accessed with `@`, e.g. `x@title`, or with
#'   [show_notes()].
#'
#' @seealso [show_notes()] to extract the footnotes.
#'
#' @section Printing:
#' An `abs_table` prints as its title followed by the tibble. With
#' `print(x, show_notes = TRUE)`, footnote markers are added where they
#' apply: to the title (whole table), to column names (whole columns), and
#' in an extra `notes` column for rows and cells. The footnotes are listed
#' below the table.
#' @export
abs_table <- S7::new_class(
  "abs_table",
  package = "ozcrime",
  parent = class_tbl,
  properties = list(
    title = S7::class_character,
    source = S7::class_character,
    notes = S7::class_data.frame
  ),
  constructor = function(
    .data = tibble::tibble(),
    title = NA_character_,
    source = NA_character_,
    notes = empty_notes()
  ) {
    obj <- S7::new_object(
      tibble::new_tibble(.data),
      title = title,
      source = source,
      notes = tibble::as_tibble(notes)
    )
    # S7 appends "S7_object" after "data.frame", which vctrs (and hence
    # dplyr) rejects: it needs "data.frame" last.
    class(obj) <- c(setdiff(class(obj), "data.frame"), "data.frame")
    obj
  },
  validator = function(self) {
    if (length(self@title) != 1) {
      return("@title must be a single string")
    }
    if (length(self@source) != 1) {
      return("@source must be a single string")
    }
    missing <- setdiff(notes_cols, names(self@notes))
    if (length(missing) > 0) {
      return(paste("@notes is missing columns:", toString(missing)))
    }
    bad <- setdiff(self@notes$scope, notes_scopes)
    if (length(bad) > 0) {
      return(paste("@notes has unknown scopes:", toString(bad)))
    }
  }
)

#' Footnotes of an ABS table
#'
#' @param x An [abs_table].
#' @param ... Not used.
#' @return A tibble of footnotes with columns `id`, `text`, `scope`, `row`
#'   and `column`; see [abs_table()].
#' @seealso [abs_table] for the class and its print method.
#' @examples
#' show_notes(offenders)
#' @export
show_notes <- S7::new_generic("show_notes", "x")

S7::method(show_notes, abs_table) <- function(x, ...) {
  x@notes
}

S7::method(print, abs_table) <- function(x, ..., show_notes = FALSE) {
  data <- tibble::new_tibble(unclass(x)[names(x)])
  notes <- x@notes
  title <- x@title
  if (show_notes && nrow(notes) > 0) {
    title <- paste0(title, markers(notes$id[notes$scope == "table"]))
    data <- add_markers(data, notes)
  }
  if (!is.na(x@title)) {
    cat(title, "\n", sep = "")
  }
  print(data, ...)
  if (show_notes && nrow(notes) > 0) {
    notes <- notes[!duplicated(notes[c("id", "text")]), ]
    label <- ifelse(is.na(notes$id), "", paste0("(", notes$id, ") "))
    cat("\n")
    for (i in seq_len(nrow(notes))) {
      cat(strwrap(paste0(label[i], notes$text[i]), exdent = 4), sep = "\n")
    }
  }
  invisible(x)
}

# "(a)(b)" from c("a", "b"), ignoring missing and repeated ids
markers <- function(id) {
  id <- unique(id[!is.na(id)])
  paste0(if (length(id) > 0) "(", id, if (length(id) > 0) ")", collapse = "")
}

# Add markers to the names of columns with column-wide notes, and a `notes`
# column with the markers of notes on rows and cells. Notes whose row
# condition or column no longer exists (e.g. after select()) are skipped.
add_markers <- function(data, notes) {
  notes <- notes[!is.na(notes$id), ]
  on_rows <- notes[!is.na(notes$row) & notes$scope != "table", ]
  on_rows <- on_rows[is.na(on_rows$column) | on_rows$column %in% names(data), ]
  row_ids <- vector("list", nrow(data))
  for (i in seq_len(nrow(on_rows))) {
    hit <- tryCatch(
      eval(str2lang(on_rows$row[i]), data, baseenv()),
      error = function(e) NULL
    )
    if (is.logical(hit) && length(hit) == nrow(data)) {
      hit <- which(hit)
      row_ids[hit] <- lapply(row_ids[hit], c, on_rows$id[i])
    }
  }
  on_cols <- notes[notes$scope == "column" & notes$column %in% names(data), ]
  new_names <- names(data)
  for (col in unique(on_cols$column)) {
    j <- match(col, names(data))
    new_names[j] <- paste0(col, markers(on_cols$id[on_cols$column == col]))
  }
  names(data) <- new_names
  if (any(lengths(row_ids) > 0)) {
    data[[if ("notes" %in% names(data)) ".notes" else "notes"]] <-
      vapply(row_ids, markers, character(1))
  }
  data
}
