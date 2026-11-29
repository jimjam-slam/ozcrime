#' Offenders by principal offence and sex, Australia
#'
#' Annual counts and rates of offenders proceeded against by police in
#' Australia, by principal offence and sex, for the financial years 2008-09
#' to 2024-25. From Table 2 of the ABS publication *Recorded Crime -
#' Offenders, 2024-25*.
#'
#' An offender is counted once per year, against their most serious
#' (principal) offence, however many offences they were proceeded against
#' for in that year.
#'
#' @format An [abs_table] (a tibble) with 816 rows and 6 columns:
#' \describe{
#'   \item{year}{Integer giving the first calendar year of the financial
#'     year (1 July to 30 June), e.g. `2008` for 2008-09.}
#'   \item{sex}{Factor with levels `Males`, `Females` and `Persons`.
#'     `Persons` includes offenders with an unknown sex.}
#'   \item{division}{Two-digit ANZSOC division code of the principal offence.
#'     `NA` for the total.}
#'   \item{offence}{Principal offence (ANZSOC division name, possibly
#'     abbreviated), or `"Total"`.}
#'   \item{number}{Number of offenders.}
#'   \item{rate}{Offenders per 100,000 persons aged 10 years and over of the
#'     given sex.}
#' }
#'
#' @details
#' The footnotes of the source table are stored with the data, together with
#' the rows and columns each applies to: see `show_notes(offenders)`.
#'
#' @source Australian Bureau of Statistics, *Recorded Crime - Offenders,
#'   2024-25*, Table 2 (data cube "1. Offenders, Australia").
#'   <https://www.abs.gov.au/statistics/people/crime-and-justice/recorded-crime-offenders/2024-25>
#'
#' @examples
#' offenders
#' show_notes(offenders)
#' subset(offenders, sex == "Persons" & offence == "Total")
"offenders"
