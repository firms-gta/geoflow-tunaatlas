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

test_that("IOTC numbers: converted once with the factor of their month, else left for the minimal factors", {
  fct <- function(gear, area, start, end, value) {
    data.frame(gear_type = gear, source_authority = "IOTC", species = "YFT", geographic_identifier = area,
               time_start = start, time_end = end, measurement_unit = "NO", measurement_value = value)
  }
  factors <- rbind(
    fct("09.32", "6100045", "2020-03-01", "2020-03-31", 0.02),   # two factors for the same month
    fct("09.32", "6100045", "2020-03-01", "2020-03-31", 0.04),
    fct("09.32", "6100045", "2020-06-01", "2020-06-30", 0.05))
  numbers <- data.frame(gear_type = "09.32", source_authority = "IOTC", species = "YFT",
                        geographic_identifier = c("6100045", "6100045", "6100050"),
                        time_start = c("2020-03-01", "2021-03-01", "2020-03-01"),
                        time_end = c("2020-03-31", "2021-03-31", "2020-03-31"),
                        measurement_unit = "no", measurement_value = 100)
  out <- gta_iotc_numbers_to_tonnes(numbers, factors)
  expect_equal(out$counts, c(month = 1, none = 2))
  expect_equal(out$converted$measurement_value, 100 * 0.03)   # mean of 0.02 and 0.04, converted once
  expect_identical(out$converted$measurement_unit, "t")
  # 2021 (no IOTC factor for that month) and another area: left in number
  expect_identical(sort(out$number$time_start), c("2020-03-01", "2021-03-01"))
  expect_true(all(out$number$measurement_unit == "no"))
})
