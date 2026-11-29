# Prepare the ANZSOC 2023 group-level lookup table.

anzsoc_codes <- readxl::read_excel("data-raw/anzsoc/ANZSOC 2023 classification structure.xlsx", 
  sheet = "Structure 2023", skip = 5) |>
  janitor::clean_names() |>
  tidyr::fill(division) |>
  dplyr::group_by(division) |>
  tidyr::fill(subdivision) |>
  dplyr::ungroup() |>
  # Keep group rows, dropping hierarchy headings and the copyright notice.
  dplyr::filter(!is.na(group))

anzsoc_codes <- anzsoc_codes |>
  tidyr::separate_wider_position(
    cols = group,
    widths = c(code = 4, 1, group = 100),
    too_few = "align_start") |>
  dplyr::mutate(
    division = stringr::str_remove(division, "^[0-9]{2}\\s+"),
    subdivision = stringr::str_remove(subdivision, "^[0-9]{3}\\s+")
  ) |>
  dplyr::select(code, division, subdivision, group)

usethis::use_data(anzsoc_codes, overwrite = TRUE)
