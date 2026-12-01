# The levels of the control data, from the control outputs of the raw datasets:
# gta_create_levels() gives the outputs of the workflow
skip_if_no_control_data()
options <- gta_default_options()
atlas <- suppressMessages(gta_create_levels(
  harmonised = list.files(expected_dir("raw"), full.names = TRUE), files = control_files(),
  options = options, steps = c("nominal", "level0", "effort", "level1"), work_dir = tempfile("gta_test_")))

for (level in c("nominal", "level0", "effort", "level1")) {
  test_that(paste("dataset", level), {
    expect_same_data(atlas[[level]], expected_dir("levels", paste0(options[[level]]$id, ".csv")))
  })
}

test_that("dataset level2", {
  skip(paste("the sample data do not allow the raising to the nominal catch to complete",
             "(the workflow stops at the same step on them): level 2 to test on fuller control data"))
})

test_that("conversion factors of the last year are used for the later years", {
  f <- data.frame(gear_type = "09.32", species = "YFT", geographic_identifier = "6100045",
                  time_start = c("2019-02-01", "2020-02-01", "2020-03-01"),
                  time_end = c("2019-02-28", "2020-02-29", "2020-03-31"),
                  measurement_value = c(0.01, 0.02, 0.03), year = c(2019, 2020, 2020))
  out <- gta_extend_conversion_factors(f, 2022)
  added <- out[out$year > 2020, ]
  expect_equal(nrow(out), 3 + 2 * 2)
  expect_identical(added$time_start, c("2021-02-01", "2021-03-01", "2022-02-01", "2022-03-01"))
  expect_identical(added$time_end, c("2021-02-28", "2021-03-31", "2022-02-28", "2022-03-31"))
  expect_equal(added$measurement_value, c(0.02, 0.03, 0.02, 0.03))
  expect_identical(gta_extend_conversion_factors(f, 2020), f)
  expect_identical(gta_extend_conversion_factors(f, -Inf), f)
})
