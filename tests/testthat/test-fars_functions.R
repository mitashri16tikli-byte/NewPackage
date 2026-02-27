test_that("fars_read errors with informative message when file is missing", {
  expect_error(
    fars_read("accident_1999.csv.bz2"),
    regexp = "does not exist|cannot|no such file",
    ignore.case = TRUE
  )
})
