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
#' @format A tibble with 816 rows and 6 columns:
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
#' Notes from the source table:
#' * Cells have been randomly adjusted to avoid releasing confidential data,
#'   so components may not sum to totals.
#' * Excludes ANZSOC division 14 (traffic and vehicle regulatory offences),
#'   subdivision 041 (dangerous or negligent operation of a vehicle) and
#'   group 1523 (breach of bail).
#' * Theft includes fare evasion from 2008-09 to 2013-14, but excludes it
#'   from 2013-14 onwards.
#' * The total includes offenders with an unknown principal offence, or for
#'   whom a principal offence could not be determined, and fare evasion.
#'   It is therefore larger than the sum of the divisions.
#' * Rates for 2016-17 to 2020-21 have been revised.
#'
#' @source Australian Bureau of Statistics, *Recorded Crime - Offenders,
#'   2024-25*, Table 2 (data cube "1. Offenders, Australia").
#'   <https://www.abs.gov.au/statistics/people/crime-and-justice/recorded-crime-offenders/2024-25>
#'
#' @examples
#' offenders
#' subset(offenders, sex == "Persons" & offence == "Total")
"offenders"
