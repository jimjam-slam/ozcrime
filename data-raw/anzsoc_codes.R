# Prepare group-level lookups using the ABS classification structures and the
# directional concordances. Keep one row per mapping, repeating group details
# for multiple matches. Some targets are supplementary (not further defined)
# codes rather than groups. Missing mappings are retained with NA targets.
# 2011 source: https://www.abs.gov.au/statistics/classifications/australian-and-new-zealand-standard-offence-classification-anzsoc/2011
# Download "Supplementary codes" as ANZSOC 2011 supplementary codes.xls.

anzsoc_codes_2023 <- readxl::read_excel("data-raw/anzsoc/ANZSOC 2023 classification structure.xlsx",
  sheet = "Structure 2023", skip = 5) |>
  janitor::clean_names() |>
  tidyr::fill(division) |>
  dplyr::group_by(division) |>
  tidyr::fill(subdivision) |>
  dplyr::ungroup() |>
  # Keep group rows, dropping hierarchy headings and the copyright notice.
  dplyr::filter(!is.na(group))

anzsoc_codes_2023 <- anzsoc_codes_2023 |>
  tidyr::separate_wider_position(
    cols = group,
    widths = c(code = 4, 1, group = 100),
    too_few = "align_start") |>
  dplyr::mutate(
    division = stringr::str_remove(division, "^[0-9]{2}\\s+"),
    subdivision = stringr::str_remove(subdivision, "^[0-9]{3}\\s+")
  ) |>
  dplyr::select(code, division, subdivision, group)

# In the 2011 workbook, division names occupy the subdivision-code column,
# and subdivision names occupy the group-code column. Excel stores codes as
# numbers, so restore leading zeros after extracting the group rows.
structure_2011 <- readxl::read_excel(
  "data-raw/anzsoc/ANZSOC 2011 supplementary codes.xls",
  sheet = "Table 3", skip = 5,
  col_names = c("division_code", "subdivision_code", "group_code", "group"),
  col_types = "text"
)

anzsoc_codes_2011 <- structure_2011 |>
  dplyr::mutate(
    division = dplyr::if_else(!is.na(division_code), subdivision_code, NA_character_),
    subdivision = dplyr::if_else(
      stringr::str_detect(subdivision_code, "^[0-9]+$"), group_code, NA_character_
    )
  ) |>
  tidyr::fill(division, subdivision) |>
  dplyr::filter(stringr::str_detect(group_code, "^[0-9]+$"), !is.na(group)) |>
  dplyr::transmute(
    code = stringr::str_pad(group_code, width = 4, pad = "0"),
    division = stringr::str_to_sentence(division), subdivision, group
  )

read_concordance <- function(sheet, target_column) {
  concordance <- readxl::read_excel(
    "data-raw/anzsoc/ANZSOC concordances 2011 and 2023.xlsx",
    sheet = sheet, skip = 4, col_names = c("from", "to")
  ) |>
    dplyr::filter(stringr::str_detect(from, "^[0-9]{4} ")) |>
    dplyr::transmute(
      code = stringr::str_sub(from, 1, 4),
      # Keep groups marked "not applicable" with an NA target when expanded.
      targets = stringr::str_extract_all(to, "(?m)^[0-9]{4}(?=\\s)")
    ) |>
    tidyr::unnest_longer(targets, keep_empty = TRUE, ptype = character())
  names(concordance)[2] <- target_column
  concordance
}

anzsoc_codes_2023 <- dplyr::left_join(
  anzsoc_codes_2023, read_concordance("2023-2011", "code_2011"), by = "code"
)
anzsoc_codes_2011 <- dplyr::left_join(
  anzsoc_codes_2011, read_concordance("2011-2023", "code_2023"), by = "code"
)
usethis::use_data(anzsoc_codes_2023, anzsoc_codes_2011, overwrite = TRUE)
