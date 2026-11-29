#' Offenders by principal offence, sex and state
#'
#' Annual counts and rates of offenders proceeded against by police, by
#' state or territory, principal offence and sex, for the financial years
#' 2008-09 to 2024-25. From Tables 7-14 of the ABS publication *Recorded
#' Crime - Offenders, 2024-25* (one table per state or territory).
#'
#' An offender is counted once per year in each state, against their most
#' serious (principal) offence, however many offences they were proceeded
#' against for in that year.
#'
#' @format An [abs_table] (a tibble) with 6,732 rows and 7 columns:
#' \describe{
#'   \item{year}{Integer giving the first calendar year of the financial
#'     year (1 July to 30 June), e.g. `2008` for 2008-09.}
#'   \item{state}{Factor giving the state or territory, in the standard ABS
#'     order (New South Wales to Australian Capital Territory).}
#'   \item{sex}{Factor with levels `Males`, `Females` and `Persons`.
#'     `Persons` includes offenders with an unknown sex.}
#'   \item{division}{Two-digit ANZSOC division code of the principal offence.
#'     `NA` for `"Fare evasion"` and `"Total"`.}
#'   \item{offence}{Principal offence (ANZSOC division name, possibly
#'     abbreviated), `"Fare evasion"` or `"Total"`.}
#'   \item{number}{Number of offenders. `NA` where not published.}
#'   \item{rate}{Offenders per 100,000 persons aged 10 years and over of the
#'     given sex in the state. `NA` where not published.}
#' }
#'
#' @details
#' Fare evasion is shown separately only for New South Wales, Victoria,
#' Queensland and South Australia, and is not published for some years.
#' The total includes it.
#'
#' Australian figures (ABS Table 2) are the sums of the counts over states,
#' apart from small differences because the ABS randomly adjusts cells to
#' protect confidentiality. Rates cannot be summed over states.
#'
#' The footnotes of the source tables are stored with the data, together
#' with the rows and columns each applies to: see `show_notes(offenders)`.
#' Notes that apply to one state only have ids starting with the state's
#' abbreviation, e.g. `"Vic-d"` for footnote (d) of the Victorian table, or
#' just `"Tas"` for an unlettered Tasmanian note. Use
#' `print(offenders, show_notes = TRUE)` to see the markers in the data.
#' Several record breaks in series for individual states.
#'
#' @seealso [show_notes()] for the footnotes, and [abs_table] for the class.
#' @family offenders datasets
#'
#' @source Australian Bureau of Statistics, *Recorded Crime - Offenders,
#'   2024-25*, Tables 7-14 (data cube "2. Offenders, states and
#'   territories").
#'   <https://www.abs.gov.au/statistics/people/crime-and-justice/recorded-crime-offenders/2024-25>
#'
#' @examples
#' offenders
#' show_notes(offenders)
#' # Australian totals
#' aus <- subset(offenders, sex == "Persons" & offence == "Total")
#' aggregate(number ~ year, data = aus, FUN = sum)
"offenders"
