#' Offenders by principal offence and age, Australia
#'
#' Annual counts and rates of offenders proceeded against by police in
#' Australia, by principal offence and age group, for the financial years
#' 2023-24 and 2024-25. From Tables 3 (counts) and 4 (rates) of the ABS
#' publication *Recorded Crime - Offenders, 2024-25*.
#'
#' An offender is counted once per year, against their most serious
#' (principal) offence, however many offences they were proceeded against
#' for in that year.
#'
#' @format An [abs_table] (a tibble) with 448 rows and 6 columns:
#' \describe{
#'   \item{year}{Integer giving the first calendar year of the financial
#'     year (1 July to 30 June), e.g. `2023` for 2023-24.}
#'   \item{age}{Factor giving the age group in years, with the same levels
#'     as in [offenders_age]. `"Total"` includes offenders with an unknown
#'     age.}
#'   \item{division}{Two-digit ANZSOC division code of the principal offence.
#'     `NA` for the total.}
#'   \item{offence}{Principal offence (ANZSOC division name, possibly
#'     abbreviated), or `"Total"`.}
#'   \item{number}{Number of offenders.}
#'   \item{rate}{Offenders per 100,000 persons in the age group.}
#' }
#'
#' @details
#' The source tables also have subtotals for ages 10-17 and 18 and over, and
#' the mean and median age for each offence. They are omitted here; the
#' subtotals are sums of the age groups.
#'
#' Rows with `offence == "Total"` match the `Persons` rows of
#' [offenders_age] for the same years.
#'
#' The footnotes of the source tables are stored with the data, together
#' with the rows and columns each applies to: see
#' `show_notes(offenders_age_offence)`.
#'
#' @seealso [show_notes()] for the footnotes, and [abs_table] for the class.
#' @family offenders datasets
#'
#' @source Australian Bureau of Statistics, *Recorded Crime - Offenders,
#'   2024-25*, Tables 3 and 4 (data cube "1. Offenders, Australia").
#'   <https://www.abs.gov.au/statistics/people/crime-and-justice/recorded-crime-offenders/2024-25>
#'
#' @examples
#' offenders_age_offence
#' show_notes(offenders_age_offence)
#' subset(offenders_age_offence, year == 2024 & offence == "Theft")
"offenders_age_offence"
