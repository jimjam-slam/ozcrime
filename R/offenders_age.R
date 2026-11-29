#' Offenders by age and sex, Australia
#'
#' Annual counts and rates of offenders proceeded against by police in
#' Australia, by age group and sex, for the financial years 2008-09 to
#' 2024-25. From Table 5 of the ABS publication *Recorded Crime - Offenders,
#' 2024-25*.
#'
#' An offender is counted once per year, however many offences they were
#' proceeded against for in that year. Age is the offender's age when
#' proceeded against.
#'
#' @format An [abs_table] (a tibble) with 714 rows and 5 columns:
#' \describe{
#'   \item{year}{Integer giving the first calendar year of the financial
#'     year (1 July to 30 June), e.g. `2008` for 2008-09.}
#'   \item{sex}{Factor with levels `Males`, `Females` and `Persons`.
#'     `Persons` includes offenders with an unknown sex.}
#'   \item{age}{Factor giving the age group in years: `"10-14"`, `"15-17"`,
#'     `"18-19"`, then five-year groups to `"60-64"`, `"65+"` and `"Total"`.
#'     `"Total"` includes offenders with an unknown age, so it can exceed
#'     the sum of the groups.}
#'   \item{number}{Number of offenders.}
#'   \item{rate}{Offenders per 100,000 persons of the given sex and age
#'     group.}
#' }
#'
#' @details
#' The source table also has subtotals for ages 10-17 and 18 and over, and
#' the mean and median age. They are omitted here; the subtotals are sums of
#' the age groups.
#'
#' The footnotes of the source table are stored with the data, together with
#' the rows and columns each applies to: see `show_notes(offenders_age)`.
#'
#' @seealso [show_notes()] for the footnotes, and [abs_table] for the class.
#' @family offenders datasets
#'
#' @source Australian Bureau of Statistics, *Recorded Crime - Offenders,
#'   2024-25*, Table 5 (data cube "1. Offenders, Australia").
#'   <https://www.abs.gov.au/statistics/people/crime-and-justice/recorded-crime-offenders/2024-25>
#'
#' @examples
#' offenders_age
#' show_notes(offenders_age)
#' subset(offenders_age, sex == "Persons" & year == 2024)
"offenders_age"
