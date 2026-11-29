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
#' @examples
#' show_notes(offenders)
#' @export
show_notes <- S7::new_generic("show_notes", "x")

S7::method(show_notes, abs_table) <- function(x, ...) {
  x@notes
}

S7::method(print, abs_table) <- function(x, ...) {
  if (!is.na(x@title)) {
    cat(x@title, "\n", sep = "")
  }
  print(tibble::new_tibble(unclass(x)[names(x)]), ...)
  invisible(x)
}
