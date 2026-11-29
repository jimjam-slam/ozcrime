example_notes <- function() {
  tibble::tibble(
    id = c(NA, "a"),
    text = c("General note.", "Rates revised."),
    scope = c("table", "cell"),
    row = c(NA, "g == \"b\""),
    column = c(NA, "y")
  )
}

example_table <- function() {
  abs_table(
    tibble::tibble(g = c("a", "b"), y = c(1, 2)),
    title = "Table 1 Example",
    source = "Example release",
    notes = example_notes()
  )
}

test_that("abs_table is a tibble with properties", {
  x <- example_table()
  expect_s3_class(x, "tbl_df")
  expect_true(S7::S7_inherits(x, abs_table))
  expect_identical(class(x)[length(class(x))], "data.frame")
  expect_identical(x@title, "Table 1 Example")
  expect_identical(show_notes(x), example_notes())
})

test_that("class and notes survive dplyr verbs", {
  x <- example_table()
  for (y in list(
    dplyr::filter(x, y > 1),
    dplyr::mutate(x, z = y * 2),
    dplyr::select(x, g),
    dplyr::arrange(x, dplyr::desc(y)),
    x[1, ]
  )) {
    expect_true(S7::S7_inherits(y, abs_table))
    expect_identical(show_notes(y), example_notes())
  }
})

test_that("validator rejects malformed notes", {
  bad <- example_notes()
  bad$column <- NULL
  expect_error(abs_table(tibble::tibble(g = 1), notes = bad), "missing columns")
  bad <- example_notes()
  bad$scope[1] <- "page"
  expect_error(abs_table(tibble::tibble(g = 1), notes = bad), "unknown scopes")
})

test_that("print shows title but not notes", {
  out <- capture.output(print(example_table()))
  expect_match(out[1], "Table 1 Example")
  expect_false(any(grepl("Rates revised|General note", out)))
})

test_that("offenders notes point at existing rows and columns", {
  n <- show_notes(offenders)
  expect_true(all(n$column[!is.na(n$column)] %in% names(offenders)))
  for (cond in n$row[!is.na(n$row)]) {
    hits <- with(offenders, eval(str2lang(cond)))
    expect_gt(sum(hits), 0, label = cond)
  }
})
