################################################################################
testthat::test_that("annual joins work with hourly, daily, and static", {
  chr_tempdir <- tempfile("join_annual_")
  dir.create(chr_tempdir)
  on.exit(unlink(chr_tempdir, recursive = TRUE), add = TRUE)

  df_observations <- data.frame(
    row_id = seq_len(7),
    site_id = c(rep("001", 5), "002", "003"),
    time = as.POSIXct(
      c(
        "2019-12-31 23:59:59", "2020-01-01 00:00:00",
        "2020-02-29 12:15:00", "2020-02-29 12:15:00",
        "2021-01-01 00:00:00", "2020-01-01 00:00:00",
        "2020-01-01 00:00:00"
      ),
      tz = "UTC"
    )
  )
  df_hourly <- df_observations[-4, c("site_id", "time")]
  df_hourly$hourly_value <- seq_len(nrow(df_hourly))
  df_daily <- data.frame(
    site_id = df_hourly$site_id,
    date = as.Date(df_hourly$time, tz = "UTC"),
    daily_value = 11:16
  )
  list_data <- list(
    observations = df_observations,
    hourly = df_hourly,
    daily = df_daily,
    static = data.frame(site_id = c("001", "002", "003"), elevation = 31:33),
    annual_2019 = data.frame(site_id = "001", year = 2019L, value = 10),
    annual_2020 = data.frame(
      site_id = c("001", "002"), year = 2020L, value = c(20, 200)
    )
  )
  chr_paths <- stats::setNames(
    file.path(chr_tempdir, paste0(names(list_data), ".parquet")),
    names(list_data)
  )
  for (chr_source in names(list_data)) {
    sedonadb::sd_write_parquet(
      sedonadb::as_sedonadb_dataframe(list_data[[chr_source]]),
      chr_paths[[chr_source]],
      single_file_output = TRUE
    )
  }

  # Separate annual batch files form one table, with one value per site/year.
  list_args <- list(
    input = chr_paths[["observations"]],
    hourly = list(weather = chr_paths[["hourly"]]),
    daily = list(smoke = chr_paths[["daily"]]),
    annual = list(landcover = chr_paths[c("annual_2019", "annual_2020")]),
    static = list(terrain = chr_paths[["static"]]),
    prefix = TRUE
  )
  chr_joined <- do.call(amadeusdb::join_covariates, c(
    list_args, list(output = file.path(chr_tempdir, "all"), na_omit = FALSE)
  ))
  df_joined <- sedonadb::sd_collect(sedonadb::sd_read_parquet(chr_joined))
  df_joined <- df_joined[order(df_joined$row_id), ]

  testthat::expect_equal(df_joined$row_id, df_observations$row_id)
  testthat::expect_equal(df_joined$time, df_observations$time)
  testthat::expect_equal(df_joined$site_id, df_observations$site_id)
  testthat::expect_equal(
    df_joined$annual_landcover_value, c(10, 20, 20, 20, NA, 200, NA)
  )
  testthat::expect_equal(
    df_joined$hourly_weather_hourly_value, c(1, 2, 3, 3, 4, 5, 6)
  )
  testthat::expect_equal(
    df_joined$daily_smoke_daily_value, c(11, 12, 13, 13, 14, 15, 16)
  )
  testthat::expect_equal(
    df_joined$static_terrain_elevation, c(rep(31, 5), 32, 33)
  )
  testthat::expect_false("year" %in% names(df_joined))

  # The default completeness filter removes unmatched annual keys.
  chr_complete <- do.call(amadeusdb::join_covariates, c(
    list_args, list(output = file.path(chr_tempdir, "complete"))
  ))
  df_complete <- sedonadb::sd_collect(sedonadb::sd_read_parquet(chr_complete))
  testthat::expect_equal(sort(df_complete$row_id), c(1L, 2L, 3L, 4L, 6L))
})

################################################################################
testthat::test_that("annual joins accept custom keys and string years", {
  chr_tempdir <- tempfile("join_annual_custom_")
  dir.create(chr_tempdir)
  on.exit(unlink(chr_tempdir, recursive = TRUE), add = TRUE)

  # Keep an existing observation year column; match using its timestamp.
  list_data <- list(
    observations = data.frame(
      Site = rep("001", 3),
      Time = as.Date(c("2019-12-31", "2020-06-01", "2021-01-01")),
      Survey.Year = 1900L,
      value = 1:3
    ),
    annual = data.frame(
      Site = rep("001", 3),
      Survey.Year = c("2019", "2020", "2021"),
      value = c(10, 20, NA_real_)
    )
  )
  chr_paths <- stats::setNames(
    file.path(chr_tempdir, paste0(names(list_data), ".parquet")),
    names(list_data)
  )
  for (chr_source in names(list_data)) {
    sedonadb::sd_write_parquet(
      sedonadb::as_sedonadb_dataframe(list_data[[chr_source]]),
      chr_paths[[chr_source]],
      single_file_output = TRUE
    )
  }
  list_args <- list(
    input = chr_paths[["observations"]],
    annual = chr_paths[["annual"]],
    locs_id = "Site", time_id = "Time", year_id = "Survey.Year"
  )
  testthat::expect_error(
    do.call(amadeusdb::join_covariates, c(
      list_args, list(output = file.path(chr_tempdir, "conflict"))
    )),
    "Conflicting data columns in annual/annual: value", fixed = TRUE
  )
  chr_joined <- do.call(amadeusdb::join_covariates, c(
    list_args,
    list(
      output = file.path(chr_tempdir, "joined"), prefix = TRUE, na_omit = FALSE
    )
  ))
  df_joined <- sedonadb::sd_collect(sedonadb::sd_read_parquet(chr_joined))
  df_joined <- df_joined[order(df_joined$value), ]
  testthat::expect_equal(df_joined$annual_annual_value, c(10, 20, NA))
  testthat::expect_equal(df_joined$Survey_Year, rep(1900L, 3))

  chr_complete <- do.call(amadeusdb::join_covariates, c(
    list_args, list(output = file.path(chr_tempdir, "complete"), prefix = TRUE)
  ))
  df_complete <- sedonadb::sd_collect(sedonadb::sd_read_parquet(chr_complete))
  testthat::expect_equal(sort(df_complete$value), 1:2)
})

################################################################################
testthat::test_that("annual joins validate source keys before writing", {
  chr_tempdir <- tempfile("join_annual_invalid_")
  dir.create(chr_tempdir)
  on.exit(unlink(chr_tempdir, recursive = TRUE), add = TRUE)

  chr_input <- file.path(chr_tempdir, "observations.parquet")
  sedonadb::sd_write_parquet(
    sedonadb::as_sedonadb_dataframe(data.frame(
      site_id = "001", time = as.POSIXct("2020-01-01", tz = "UTC")
    )),
    chr_input, single_file_output = TRUE
  )
  list_invalid <- list(
    duplicate = data.frame(
      site_id = c("001", "001"), year = c("2020", "02020"), value = 1:2
    ),
    missing_year = data.frame(site_id = "001", year = NA_integer_, value = 1),
    missing_site = data.frame(site_id = NA_character_, year = 2020L, value = 1)
  )
  for (chr_case in names(list_invalid)) {
    chr_annual <- file.path(chr_tempdir, paste0(chr_case, ".parquet"))
    sedonadb::sd_write_parquet(
      sedonadb::as_sedonadb_dataframe(list_invalid[[chr_case]]),
      chr_annual, single_file_output = TRUE
    )
    chr_output <- file.path(chr_tempdir, paste0("output_", chr_case))
    testthat::expect_error(
      amadeusdb::join_covariates(
        input = chr_input, output = chr_output,
        annual = list(landcover = chr_annual)
      ),
      "Duplicate or missing normalized join keys in source: annual/landcover",
      fixed = TRUE
    )
    testthat::expect_length(
      list.files(chr_output, pattern = "\\.parquet$", recursive = TRUE), 0L
    )
  }
  testthat::expect_error(
    amadeusdb::join_covariates(
      input = chr_input, output = file.path(chr_tempdir, "schema"),
      annual = chr_input
    ),
    "join columns in annual/annual", fixed = TRUE
  )
  testthat::expect_error(
    amadeusdb::join_covariates(
      input = chr_input, output = file.path(chr_tempdir, "resolution"),
      annual = 1L
    ),
    "Assertion on 'annual' failed", fixed = TRUE
  )
  testthat::expect_error(
    amadeusdb::join_covariates(
      input = chr_input, output = file.path(chr_tempdir, "year_id"),
      year_id = ""
    ),
    "Assertion on 'year_id' failed", fixed = TRUE
  )
  testthat::expect_error(
    amadeusdb::join_covariates(
      input = chr_input, output = file.path(chr_tempdir, "keys"),
      year_id = "site_id"
    ),
    "duplicated values"
  )
})
