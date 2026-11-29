#' ANZSOC 2023 offence codes
#'
#' A lookup table of four-digit group codes and their division, subdivision,
#' and group names from
#' the Australian and New Zealand Standard Offence Classification (ANZSOC),
#' 2023, published by the Australian Bureau of Statistics (ABS).
#'
#' @format A tibble with 168 rows and 4 columns:
#' \describe{
#'   \item{code}{Four-digit offence classification code stored as a character
#'     string, with leading zeros preserved (for example, `"0100"`).}
#'   \item{division}{Character name of the division containing the group,
#'     without its two-digit code.}
#'   \item{subdivision}{Character name of the subdivision containing the group,
#'     without its three-digit code.}
#'   \item{group}{Character name of the offence group, without its four-digit
#'     code.}
#' }
#' @details
#' The table contains one row per group, including code `9999` (Unknown).
#' Supplementary "not further defined" codes from the separate four-digit
#' structure sheet are not included. In group names, "nec" means
#' "not elsewhere classified".
#'
#' The source is the sheet "Structure 2023" in the ABS workbook
#' "ANZSOC 2023 classification structure.xlsx". Division and subdivision
#' headings are carried down to their groups, and heading rows and the
#' copyright notice are removed. Codes are separated from names.
#' @source
#' Australian Bureau of Statistics,
#' [Australian and New Zealand Standard Offence Classification (ANZSOC), 2023](https://www.abs.gov.au/statistics/classifications/australian-and-new-zealand-standard-offence-classification-anzsoc/2023),
#' classification structure download.
#' @examples
#' head(anzsoc_codes)
#'
#' # Look up a code.
#' subset(anzsoc_codes, code == "0110")
"anzsoc_codes"
