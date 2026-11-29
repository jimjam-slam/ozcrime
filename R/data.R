#' ANZSOC 2023 offence codes
#'
#' A lookup table of four-digit group codes and their division, subdivision,
#' and group names from the Australian and New Zealand Standard Offence
#' Classification (ANZSOC), 2023, with concordant 2011 codes.
#'
#' @format A tibble with 227 rows and 5 columns:
#' \describe{
#'   \item{code}{Four-digit 2023 offence group code stored as a character
#'     string, with leading zeros preserved (for example, `"0110"`).}
#'   \item{division}{Character name of the division containing the group,
#'     without its two-digit code.}
#'   \item{subdivision}{Character name of the subdivision containing the group,
#'     without its three-digit code.}
#'   \item{group}{Character name of the offence group, without its four-digit
#'     code.}
#'   \item{code_2011}{Four-digit 2011 code stored as a character string,
#'     from the ABS 2023-to-2011 concordance. Multiple matches have separate
#'     rows with the same group details. `NA` means no concordance is supplied
#'     or applicable.}
#' }
#' @details
#' The table contains 168 groups, including code `9999` (Unknown), with one
#' row per concordant code and repeated group details for multiple matches.
#' Supplementary "not further defined" codes from the separate four-digit
#' structure sheet are not included as rows. In group names, "nec" means
#' "not elsewhere classified".
#'
#' The structure comes from the sheet "Structure 2023" in the ABS workbook
#' "ANZSOC 2023 classification structure.xlsx". Division and subdivision
#' headings are carried down to their groups, and heading rows and the
#' copyright notice are removed. Codes are separated from names.
#'
#' Concordances come from the sheet "2023-2011" in
#' "ANZSOC concordances 2011 and 2023.xlsx". They are not necessarily
#' one-to-one or reversible. All listed target codes are retained, including
#' supplementary codes that do not appear as rows in [anzsoc_codes_2011].
#' Code `0444` (Coercive control) is marked "not applicable" in the
#' concordance, and `9999` is absent; both have `NA` mappings.
#' @source
#' Australian Bureau of Statistics,
#' [Australian and New Zealand Standard Offence Classification (ANZSOC), 2023](https://www.abs.gov.au/statistics/classifications/australian-and-new-zealand-standard-offence-classification-anzsoc/2023),
#' classification structure and concordance downloads.
#' @seealso [anzsoc_codes_2011]
#' @examples
#' head(anzsoc_codes_2023)
#' subset(anzsoc_codes_2023, code == "0110")
#'
#' # A group can have more than one concordant code.
#' subset(anzsoc_codes_2023, code == "0212")
"anzsoc_codes_2023"

#' ANZSOC 2011 offence codes
#'
#' A lookup table of four-digit group codes and their division, subdivision,
#' and group names from the Australian and New Zealand Standard Offence
#' Classification (ANZSOC), 2011, with concordant 2023 codes.
#'
#' @format A tibble with 229 rows and 5 columns:
#' \describe{
#'   \item{code}{Four-digit 2011 offence group code stored as a character
#'     string, with leading zeros preserved (for example, `"0111"`).}
#'   \item{division}{Character name of the division containing the group,
#'     without its two-digit code.}
#'   \item{subdivision}{Character name of the subdivision containing the group,
#'     without its three-digit code.}
#'   \item{group}{Character name of the offence group, without its four-digit
#'     code.}
#'   \item{code_2023}{Four-digit 2023 code stored as a character string,
#'     from the ABS 2011-to-2023 concordance. Multiple matches have separate
#'     rows with the same group details. `NA` means no concordance is supplied
#'     or applicable.}
#' }
#' @details
#' The table contains 131 groups from "Table 3" (Divisions,
#' Subdivisions and Groups) in the 2011 "Supplementary codes" workbook.
#' Each concordant code has a separate row, with repeated group details for
#' multiple matches. Groups without a mapping have one row with `NA`.
#' Division and subdivision headings are carried down to their groups.
#' Codes are stored as character strings with leading zeros restored;
#' division names use sentence case; other names retain the source spelling
#' and capitalisation. Supplementary
#' "not further defined" codes are not included as rows.
#'
#' Concordances come from the sheet "2011-2023" in
#' "ANZSOC concordances 2011 and 2023.xlsx", available with the 2023 release.
#' They are not necessarily one-to-one or reversible. All listed target
#' codes are retained, including supplementary codes that do not appear
#' as rows in [anzsoc_codes_2023].
#' @source
#' Australian Bureau of Statistics,
#' [Australian and New Zealand Standard Offence Classification (ANZSOC), 2011](https://www.abs.gov.au/statistics/classifications/australian-and-new-zealand-standard-offence-classification-anzsoc/2011),
#' Supplementary codes download; and
#' [ANZSOC, 2023](https://www.abs.gov.au/statistics/classifications/australian-and-new-zealand-standard-offence-classification-anzsoc/2023),
#' concordance download.
#' @seealso [anzsoc_codes_2023]
#' @examples
#' head(anzsoc_codes_2011)
#' subset(anzsoc_codes_2011, code == "0111")
#' subset(anzsoc_codes_2011, code == "0211")
"anzsoc_codes_2011"
