################################################################################
# Shared temporal validation for daily/hourly and annual Sedona calculations.

check_test_args <- function(output) {
  list(
    locs = sf::st_as_sf(
      data.frame(site_id = "a", lon = -79, lat = 36),
      coords = c("lon", "lat"), crs = 4326
    ),
    input = testthat::test_path("..", "testdata", "tri"),
    output = output,
    batch = 1L,
    raster = FALSE
  )
}

testthat::test_that("check_arguments; date and year inputs", {
  output <- tempfile("check_temporal_")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  args <- check_test_args(output)
  testthat::expect_no_error(do.call(amadeusdb::check_arguments, c(
    args, list(date = c("2018-01-01", "2018-12-31"))
  )))
  for (year in list(2018L, 2018, c(2020L, 2018L, 2018L), c(1, 9999))) {
    testthat::expect_no_error(do.call(amadeusdb::check_arguments, c(
      args, list(year = year)
    )))
  }
})

testthat::test_that("check_arguments; exactly one temporal input is required", {
  output <- tempfile("check_temporal_missing_")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  args <- check_test_args(output)
  for (temporal in list(
    list(), list(date = NULL, year = NULL),
    list(date = c("2018-01-01", "2018-12-31"), year = 2018L)
  )) {
    testthat::expect_error(
      do.call(amadeusdb::check_arguments, c(args, temporal)),
      "Supply exactly one of `date` or `year`", fixed = TRUE
    )
  }
  testthat::expect_false(dir.exists(output))
})

testthat::test_that("check_arguments; invalid dates and years", {
  output <- tempfile("check_temporal_invalid_")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  args <- check_test_args(output)
  list_dates <- list(character(), "2018-01-01", rep("2018-01-01", 3), 2018:2019)
  for (date in list_dates) {
    testthat::expect_error(
      do.call(amadeusdb::check_arguments, c(args, list(date = date))), "date"
    )
  }
  for (year in list(
    numeric(), NA_real_, NaN, Inf, -Inf, 0, -1, 10000, 2018.5,
    c(2018, NA), "2018", TRUE
  )) {
    testthat::expect_error(
      do.call(amadeusdb::check_arguments, c(args, list(year = year))), "year"
    )
  }
  testthat::expect_false(dir.exists(output))
})
