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
  for (res in list(
    dplyr::filter(x, y > 1),
    dplyr::mutate(x, z = y * 2),
    dplyr::select(x, g),
    dplyr::arrange(x, dplyr::desc(y)),
    x[1, ]
  )) {
    expect_true(S7::S7_inherits(res, abs_table))
    expect_identical(show_notes(res), example_notes())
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

test_that("print with show_notes = TRUE shows markers and footnotes", {
  x <- example_table()
  x@notes <- rbind(
    x@notes,
    tibble::tibble(
      id = c("b", "c"),
      text = c("Groups abbreviated.", "Title note."),
      scope = c("column", "table"),
      row = NA,
      column = c("g", NA)
    )
  )
  out <- capture.output(print(x, show_notes = TRUE))
  expect_match(out[1], "Table 1 Example(c)", fixed = TRUE)
  expect_true(any(grepl("`g(b)`", out, fixed = TRUE)))
  # cell note (a) applies to the row with g == "b" only
  expect_match(grep("^2 ", out, value = TRUE), "(a)", fixed = TRUE)
  expect_no_match(grep("^1 ", out, value = TRUE), "(a)", fixed = TRUE)
  expect_true("General note." %in% out)
  expect_true("(a) Rates revised." %in% out)
  expect_true("(c) Title note." %in% out)
})

test_that("show_notes markers skip notes on dropped columns", {
  out <- capture.output(print(dplyr::select(example_table(), g), show_notes = TRUE))
  expect_false(any(grepl("notes", out[2:3])))
  expect_true("(a) Rates revised." %in% out)
})

test_that("dataset notes point at existing rows and columns", {
  for (d in list(offenders, offenders_age, offenders_age_offence)) {
    n <- show_notes(d)
    expect_true(all(n$column[!is.na(n$column)] %in% names(d)))
    for (cond in n$row[!is.na(n$row)]) {
      hits <- with(d, eval(str2lang(cond)))
      expect_gt(sum(hits), 0, label = cond)
    }
  }
})
