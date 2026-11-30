overlap_data <- function() {
  data.frame(
    source_authority = c("IATTC", "WCPFC", "WCPFC", "IATTC", "IATTC", "WCPFC", "IOTC"),
    species = c("MZZ", "YFT", "MZZ", "SKJ", "MZZ", "MZZ", "MZZ"),
    gear_type = "01.1", fishing_fleet = "USA", fishing_mode = "UNK",
    time_start = "2000-01-01", time_end = "2000-12-31",
    # square 6200130: WCPFC reports it at 1 degree (5201131), IATTC at 5 degrees
    geographic_identifier = c("6200130", "5201131", "6200140", "6200140", "6200150", "6200150", "6200130"),
    measurement = "catch", measurement_type = "RC", measurement_unit = "t",
    measurement_value = 1:7, measurement_processing_level = "original_sample",
    stringsAsFactors = FALSE
  )
}

test_that("an unknown species is removed where the other tRFMO reports known species", {
  res <- function_overlapped(overlap_data(), con = NULL, rfmo_to_keep = "WCPFC",
                             rfmo_not_to_keep = "IATTC",
                             strata = c("geographic_identifier", "species", "year"),
                             opts = list(fact = "catch"))
  kept <- sort(res$measurement_value)
  # 1: IATTC MZZ removed, WCPFC reports YFT in the same 5 degree square (at 1 degree)
  # 3: WCPFC MZZ removed although WCPFC has priority, IATTC reports SKJ there
  # 4: IATTC SKJ kept, no WCPFC SKJ there
  # 5 and 6: both MZZ, priority to WCPFC
  # 7: other tRFMO, unchanged
  expect_equal(kept, c(2L, 4L, 6L, 7L))
  expect_equal(res$geographic_identifier[res$measurement_value == 2], "5201131")
})

test_that("without removing_unk only the priority applies", {
  res <- function_overlapped(overlap_data(), con = NULL, rfmo_to_keep = "WCPFC",
                             rfmo_not_to_keep = "IATTC",
                             strata = c("geographic_identifier", "species", "year"),
                             opts = list(fact = "catch"), removing_unk = FALSE)
  expect_equal(sort(res$measurement_value), c(1L, 2L, 3L, 4L, 6L, 7L))
})
