test_that("ANZSOC lookups have complete hierarchies repeated for each mapping", {
  for (year in c("2011", "2023")) {
    x <- get(paste0("anzsoc_codes_", year))
    target <- if (year == "2011") "code_2023" else "code_2011"
    expect_named(x, c("code", "division", "subdivision", "group", target))
    expect_equal(nrow(x), if (year == "2011") 229L else 227L)
    expect_equal(length(unique(x$code)), if (year == "2011") 131L else 168L)
    expect_equal(nrow(unique(x[1:4])), length(unique(x$code)))
    expect_identical(anyDuplicated(x[c("code", target)]), 0L)
    expect_true(all(grepl("^[0-9]{4}$", x$code)))
    expect_false(anyNA(x[1:4]))
    expect_type(x[[target]], "character")
    expect_true(all(grepl("^[0-9]{4}$", x[[target]][!is.na(x[[target]])])))
  }
  murder <- subset(anzsoc_codes_2011, code == "0111")
  expect_identical(murder$division, "Homicide and related offences")
  expect_identical(murder$subdivision, "Murder")
  expect_identical(murder$group, "Murder")
})

test_that("directional concordances retain single and multiple matches", {
  from_2023 <- function(code) {
    anzsoc_codes_2023$code_2011[anzsoc_codes_2023$code == code]
  }
  from_2011 <- function(code) {
    anzsoc_codes_2011$code_2023[anzsoc_codes_2011$code == code]
  }
  expect_identical(from_2023("0110"), "0111")
  expect_identical(from_2011("0111"), "0110")
  expect_identical(from_2023("0212"), c("0211", "0212"))
  expect_identical(
    from_2011("0211"), c("0210", "0211", "0212", "0220", "0221", "0222")
  )
  expect_identical(from_2023("0444"), NA_character_)
  expect_identical(from_2023("9999"), NA_character_)
})
