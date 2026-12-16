################################################################################
# Unit, integration, and amadeus alignment checks for sedona_tri().

################################################################################
# Fixture helpers.
################################################################################
tri_test_locs <- function(type = "points") {
  # ----------------------------------------------------------------------------
  df <- data.frame(
    site_id = c("b", "a", "c"),
    lon = c(-78.8277, -79, -78.82),
    lat = c(35.95013, 36.1, 35.945)
  )
  # ----------------------------------------------------------------------------
  if (type == "data.frame") {
    # --------------------------------------------------------------------------
    return(df)
  }
  # ----------------------------------------------------------------------------
  locs <- sf::st_as_sf(df, coords = c("lon", "lat"), crs = 4326)
  # ----------------------------------------------------------------------------
  if (type %in% c("polygons", "multipolygons")) {
    # --------------------------------------------------------------------------
    sf::st_geometry(locs) <- sf::st_sfc(
      lapply(seq_len(nrow(df)), function(i) {
        # ----------------------------------------------------------------------
        x <- df$lon[i]
        # ----------------------------------------------------------------------
        y <- df$lat[i]
        sf::st_polygon(list(matrix(
          c(
            x - 0.001,
            y - 0.001,
            x + 0.001,
            y - 0.001,
            x + 0.001,
            y + 0.001,
            x - 0.001,
            y + 0.001,
            x - 0.001,
            y - 0.001
          ),
          ncol = 2,
          byrow = TRUE
        )))
      }),
      crs = 4326
    )
    # --------------------------------------------------------------------------
    if (type == "multipolygons") locs <- sf::st_cast(locs, "MULTIPOLYGON")
  }
  locs
}

################################################################################
tri_test_run <- function(output, ..., year = 2018L, locs = tri_test_locs()) {
  # ----------------------------------------------------------------------------
  amadeusdb::sedona_tri(
    year = year,
    input = testthat::test_path("..", "testdata", "tri"),
    output = output,
    locs = locs,
    ...
  )
}

################################################################################
tri_test_collect <- function(paths) {
  # ----------------------------------------------------------------------------
  df <- sedonadb::sd_collect(sedonadb::sd_read_parquet(paths))
  # ----------------------------------------------------------------------------
  df <- df[order(df$site_id, df$year), , drop = FALSE]
  # ----------------------------------------------------------------------------
  rownames(df) <- NULL
  df
}

################################################################################
tri_test_checksums <- function(paths) {
  # ----------------------------------------------------------------------------
  files <- unlist(lapply(paths, function(path) {
    if (dir.exists(path)) {
      list.files(path, full.names = TRUE, recursive = TRUE)
    } else {
      path
    }
  }), use.names = FALSE)
  # ----------------------------------------------------------------------------
  tools::md5sum(files)
}

################################################################################
# Success cases.
################################################################################
testthat::test_that("sedona_tri; location classes and Parquet schema", {
  # ----------------------------------------------------------------------------
  chr_output <- tempfile("tri_types_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(chr_output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  for (type in c(
    "points",
    "polygons",
    "multipolygons",
    "data.frame",
    "terra_points",
    "terra_polygons",
    "projected"
  )) {
    # --------------------------------------------------------------------------
    locs <- if (startsWith(type, "terra_")) {
      terra::vect(tri_test_locs(sub("terra_", "", type)))
    } else if (type == "projected") {
      sf::st_transform(tri_test_locs(), 32617)
    } else {
      tri_test_locs(type)
    }
    # --------------------------------------------------------------------------
    result <- withVisible(tri_test_run(
      file.path(chr_output, type),
      locs = locs
    ))
    # --------------------------------------------------------------------------
    testthat::expect_false(result$visible)
    # --------------------------------------------------------------------------
    testthat::expect_match(basename(result$value), "^tri_2018_2018.parquet$")
    # --------------------------------------------------------------------------
    testthat::expect_true(dir.exists(result$value))
    # --------------------------------------------------------------------------
    db <- sedonadb::sd_read_parquet(result$value)
    # --------------------------------------------------------------------------
    testthat::expect_s3_class(db, "sedonadb_dataframe")
    # --------------------------------------------------------------------------
    df <- sedonadb::sd_collect(db)
    # --------------------------------------------------------------------------
    testthat::expect_equal(dim(df), c(3L, 8L))
    # --------------------------------------------------------------------------
    chr_expected <- c(
      "site_id",
      "year",
      "STACK_AIR_100_01000",
      "STACK_AIR_200_01000",
      "STACK_AIR_100_10000",
      "STACK_AIR_200_10000",
      "STACK_AIR_100_50000",
      "STACK_AIR_200_50000"
    )
    # --------------------------------------------------------------------------
    testthat::expect_named(df, chr_expected)
    # --------------------------------------------------------------------------
    testthat::expect_type(df$site_id, "character")
    # --------------------------------------------------------------------------
    testthat::expect_type(df$year, "integer")
    # --------------------------------------------------------------------------
    testthat::expect_equal(df$year, rep(2018L, 3))
    # --------------------------------------------------------------------------
    testthat::expect_true(all(vapply(df[-(1:2)], is.double, logical(1))))
    # --------------------------------------------------------------------------
    testthat::expect_true(all(as.matrix(df[-(1:2)]) >= 0))
  }
})

################################################################################
# Alignment.
################################################################################
testthat::test_that("sedona_tri == calculate_tri; geometry and decay options", {
  # ----------------------------------------------------------------------------
  chr_output <- tempfile("tri_alignment_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(chr_output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  list_cases <- list(
    points = list(),
    polygons = list(type = "polygons"),
    multipolygons = list(type = "multipolygons"),
    buffered = list(radius = 100),
    all_sources = list(use_threshold = FALSE),
    scalar_C0 = list(C0 = "STACK_AIR_100"),
    mapped_C0 = list(C0 = c("STACK_AIR_200", "STACK_AIR_100")),
    industry = list(industry_group = "industry_sector_code"),
    multiple_variables = list(variables = c("STACK_AIR", "FUGITIVE_AIR")),
    single = list(chemical = "benzene", C0 = "STACK_AIR_100")
  )
  # ----------------------------------------------------------------------------
  for (case in names(list_cases)) {
    # --------------------------------------------------------------------------
    args <- list_cases[[case]]
    # --------------------------------------------------------------------------
    locs <- tri_test_locs(if (is.null(args$type)) "points" else args$type)
    # --------------------------------------------------------------------------
    args$type <- NULL
    # --------------------------------------------------------------------------
    variables <- if (is.null(args$variables)) "STACK_AIR" else args$variables
    # --------------------------------------------------------------------------
    industry <- if (is.null(args$industry_group)) {
      "none"
    } else {
      args$industry_group
    }
    # --------------------------------------------------------------------------
    radius <- if (is.null(args$radius)) 0 else args$radius
    # --------------------------------------------------------------------------
    threshold <- if (is.null(args$use_threshold)) TRUE else args$use_threshold
    # --------------------------------------------------------------------------
    from <- amadeus::process_tri(
      path = testthat::test_path("..", "testdata", "tri"),
      year = 2018L,
      variables = variables,
      chemical = args$chemical,
      industry_group = industry
    )
    # --------------------------------------------------------------------------
    prepared <- amadeusdb::prepare_locs(
      locs,
      "site_id",
      crs = amadeusdb:::.amadeusdb$list_crs$tri$crs,
      radius = radius
    )
    # --------------------------------------------------------------------------
    expected <- suppressMessages(amadeus::calculate_tri(
      from = from,
      locs = prepared,
      decay_range = c(1500L, 10000L, 50000L),
      C0 = args$C0,
      use_threshold = threshold
    ))
    # --------------------------------------------------------------------------
    expected <- as.data.frame(expected[order(expected$site_id), ])
    # --------------------------------------------------------------------------
    names(expected)[names(expected) == "time"] <- "year"
    # --------------------------------------------------------------------------
    rownames(expected) <- NULL
    # --------------------------------------------------------------------------
    paths <- do.call(
      tri_test_run,
      c(
        list(
          output = file.path(chr_output, case),
          locs = locs,
          decay_range = c(1500L, 10000L, 50000L)
        ),
        args
      )
    )
    # --------------------------------------------------------------------------
    actual <- tri_test_collect(paths)
    # --------------------------------------------------------------------------
    testthat::expect_equal(dim(actual), dim(expected), info = case)
    # --------------------------------------------------------------------------
    testthat::expect_setequal(names(actual), names(expected))
    # --------------------------------------------------------------------------
    testthat::expect_equal(actual$site_id, expected$site_id, info = case)
    # --------------------------------------------------------------------------
    testthat::expect_equal(actual$year, expected$year, info = case)
    # --------------------------------------------------------------------------
    testthat::expect_equal(
      actual,
      expected[, names(actual)],
      tolerance = 1e-10,
      info = case
    )
  }
})

################################################################################
testthat::test_that("sedona_tri == calculate_tri; input CRSs", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_input_crs_")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  from <- amadeus::process_tri(
    testthat::test_path("..", "testdata", "tri"), year = 2018L
  )
  crs_tri <- amadeusdb:::.amadeusdb$list_crs$tri$crs
  testthat::expect_equal(crs_tri$epsg, 4269L)
  testthat::expect_true(crs_tri == sf::st_crs(terra::crs(from)))
  # ----------------------------------------------------------------------------
  for (crs in c(4269L, 4326L, 32617L)) {
    locs <- sf::st_transform(tri_test_locs(), crs)
    expected <- suppressMessages(amadeus::calculate_tri(
      from = from, locs = locs, decay_range = c(1000L, 10000L)
    ))
    expected <- as.data.frame(expected[order(expected$site_id), ])
    names(expected)[names(expected) == "time"] <- "year"
    rownames(expected) <- NULL
    # --------------------------------------------------------------------------
    actual <- tri_test_collect(tri_test_run(
      file.path(output, as.character(crs)),
      locs = locs, decay_range = c(1000L, 10000L)
    ))
    testthat::expect_equal(
      actual, expected[names(actual)], tolerance = 1e-10,
      info = paste("Input EPSG:", crs)
    )
  }
})

################################################################################
testthat::test_that("sedona_tri == calculate_tri; geo neighbour cutoffs", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_geo_cutoffs_")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  df <- data.frame(
    lon = c(-79, -79, -78.445), lat = c(36, 36.45, 36),
    STACK_AIR_100 = c(2, 1e6, 2e6), STACK_AIR_200 = c(5, 7, 11)
  )
  from <- terra::vect(df, geom = c("lon", "lat"), crs = "EPSG:4269")
  attr(from, "tri_year") <- 2018L
  attr(from, "tri_target_fields") <- c("STACK_AIR_100", "STACK_AIR_200")
  locs <- sf::st_as_sf(
    data.frame(site_id = c("a", "b", "c"), df[c("lon", "lat")]),
    coords = c("lon", "lat"), crs = 4269L
  )
  # ----------------------------------------------------------------------------
  # Both disagreement directions occur around the 50 km neighbour cutoff.
  geo <- terra::distance(from, from, method = "geo")
  haversine <- terra::distance(from, from, method = "haversine")
  testthat::expect_lt(geo[1, 2], 50000)
  testthat::expect_gt(haversine[1, 2], 50000)
  testthat::expect_gt(geo[1, 3], 50000)
  testthat::expect_lt(haversine[1, 3], 50000)
  pairs <- amadeusdb:::tri_distances(terra::vect(locs), from, 1:3, 1:3, 50000)
  testthat::expect_equal(
    unname(as.matrix(pairs[c("loc_row", "source_row")])),
    unname(terra::nearby(
      terra::vect(locs), from, distance = 50000, method = "geo"
    ))
  )
  # ----------------------------------------------------------------------------
  testthat::local_mocked_bindings(
    process_tri = function(...) from, .package = "amadeus"
  )
  for (threshold in c(TRUE, FALSE)) {
    expected <- suppressMessages(amadeus::calculate_tri(
      from = from, locs = locs, decay_range = c(10000L, 20000L),
      use_threshold = threshold
    ))
    expected <- as.data.frame(expected[order(expected$site_id), ])
    names(expected)[names(expected) == "time"] <- "year"
    rownames(expected) <- NULL
    actual <- tri_test_collect(tri_test_run(
      file.path(output, as.character(threshold)), locs = locs,
      decay_range = c(10000L, 20000L), use_threshold = threshold
    ))
    testthat::expect_equal(actual, expected[names(actual)], tolerance = 1e-10)
  }
})

################################################################################
testthat::test_that("sedona_tri == calculate_tri; polygon neighbours", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_polygon_selection_")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  square <- function(radius) {
    cbind(
      500000 + c(-radius, radius, radius, -radius, -radius),
      4000000 + c(-radius, -radius, radius, radius, -radius)
    )
  }
  hole <- sf::st_polygon(list(square(10000), square(6000)[5:1, ]))
  anchor <- sf::st_polygon(list(square(100)))
  cases <- list(
    hole = sf::st_sf(site_id = "a", geometry = sf::st_sfc(hole, crs = 32617)),
    global = sf::st_sf(
      site_id = c("a", "b"), geometry = sf::st_sfc(hole, anchor, crs = 32617)
    )
  )
  from <- terra::vect(
    data.frame(
      x = c(500000, 504500), y = 4000000,
      STACK_AIR_100 = c(2e6, 3), STACK_AIR_200 = c(5e6, 7)
    ),
    geom = c("x", "y"), crs = "EPSG:32617"
  )
  attr(from, "tri_year") <- 2018L
  attr(from, "tri_target_fields") <- c("STACK_AIR_100", "STACK_AIR_200")
  testthat::local_mocked_bindings(
    process_tri = function(...) from, .package = "amadeus"
  )
  # ----------------------------------------------------------------------------
  # Separate location blocks must still share the full-location source buffers.
  split_blocks <- amadeusdb::batch_split
  testthat::local_mocked_bindings(
    batch_split = function(df, batch) {
      if (inherits(df, "sf")) {
        as.list(seq_len(nrow(df)))
      } else {
        split_blocks(df, batch)
      }
    },
    .package = "amadeusdb"
  )
  outputs <- list()
  for (case in names(cases)) {
    expected <- suppressMessages(amadeus::calculate_tri(
      from = from, locs = cases[[case]], decay_range = c(1000L, 2000L)
    ))
    expected <- as.data.frame(expected[order(expected$site_id), ])
    names(expected)[names(expected) == "time"] <- "year"
    rownames(expected) <- NULL
    actual <- tri_test_collect(tri_test_run(
      file.path(output, case), locs = cases[[case]],
      decay_range = c(1000L, 2000L)
    ))
    testthat::expect_equal(actual, expected[names(actual)], tolerance = 1e-10)
    outputs[[case]] <- actual
  }
  # ----------------------------------------------------------------------------
  # The central source is excluded by the hole's 5 km buffer. The second
  # location admits it globally, while weights still use the 6 km geometry gap.
  testthat::expect_equal(
    outputs$hole$STACK_AIR_100_01000, 3 * exp(-4.5), tolerance = 1e-10
  )
  testthat::expect_equal(
    outputs$global$STACK_AIR_100_01000[1],
    2e6 * exp(-18) + 3 * exp(-4.5), tolerance = 1e-10
  )
})

################################################################################
testthat::test_that("sedona_tri; non-air fields have range suffixes", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_water_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  actual <- tri_test_collect(tri_test_run(
    output,
    variables = c("STACK_AIR", "WATER"),
    decay_range = c(1500L, 50000L)
  ))
  # ----------------------------------------------------------------------------
  from <- amadeus::process_tri(
    path = testthat::test_path("..", "testdata", "tri"),
    year = 2018L,
    variables = c("STACK_AIR", "WATER")
  )
  # ----------------------------------------------------------------------------
  for (r in c(1500L, 50000L)) {
    # --------------------------------------------------------------------------
    expected <- suppressMessages(amadeus::calculate_tri(
      from = from,
      locs = tri_test_locs(),
      decay_range = r
    ))
    # --------------------------------------------------------------------------
    expected <- expected[order(expected$site_id), ]
    # --------------------------------------------------------------------------
    for (field in c("WATER_100", "WATER_200")) {
      # ------------------------------------------------------------------------
      testthat::expect_equal(
        actual[[sprintf("%s_%05d", field, r)]],
        expected[[field]],
        tolerance = 1e-10
      )
    }
  }
})

################################################################################
# Field mapping.
################################################################################
testthat::test_that("tri_fields; infer targets without metadata", {
  # ----------------------------------------------------------------------------
  from <- amadeus::process_tri(
    testthat::test_path("..", "testdata", "tri"), year = 2018L
  )
  ranges <- c(1000L, 10000L)
  expected <- amadeusdb:::tri_fields(from, C0 = NULL, decay_range = ranges)
  # ----------------------------------------------------------------------------
  # Missing and empty metadata both infer release fields, excluding coordinates.
  for (metadata in list(NULL, character(0))) {
    attr(from, "tri_target_fields") <- metadata
    actual <- amadeusdb:::tri_fields(from, C0 = NULL, decay_range = ranges)
    testthat::expect_identical(actual, expected)
    testthat::expect_identical(
      actual$columns,
      c(
        "STACK_AIR_100_01000", "STACK_AIR_200_01000",
        "STACK_AIR_100_10000", "STACK_AIR_200_10000"
      )
    )
  }
})

################################################################################
# Distance calculations.
################################################################################
testthat::test_that("sedona_tri; reuse distances across fields and ranges", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_reuse_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  original <- amadeusdb:::tri_distances
  # ----------------------------------------------------------------------------
  calls <- 0L
  # ----------------------------------------------------------------------------
  testthat::local_mocked_bindings(
    tri_distances = function(...) {
      # ------------------------------------------------------------------------
      calls <<- calls + 1L
      original(...)
    },
    .package = "amadeusdb"
  )
  # ----------------------------------------------------------------------------
  paths <- tri_test_run(
    output,
    variables = c("STACK_AIR", "FUGITIVE_AIR"),
    decay_range = c(1000L, 1500L, 10000L, 50000L)
  )
  # ----------------------------------------------------------------------------
  testthat::expect_equal(calls, 1L)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(ncol(tri_test_collect(paths)), 18L)
})

################################################################################
testthat::test_that("sedona_tri; reuse setup across years and blocks", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_setup_reuse_")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  sources <- lapply(2018:2020, function(year) {
    source <- amadeus::process_tri(
      testthat::test_path("..", "testdata", "tri"),
      year = year,
      variables = c("STACK_AIR", "FUGITIVE_AIR")
    )
    # Equivalent NAD83 definitions may have different WKT across GDAL builds.
    original_crs <- terra::crs(source)
    terra::crs(source) <- sub(
      '"[^"]+"', paste0('"Equivalent CRS ', year, '"'), original_crs
    )
    testthat::expect_false(identical(terra::crs(source), original_crs))
    testthat::expect_true(terra::same.crs(source, original_crs))
    source
  })
  testthat::local_mocked_bindings(
    process_tri = function(..., year) sources[[year - 2017L]],
    .package = "amadeus"
  )
  # ----------------------------------------------------------------------------
  read_template <- amadeusdb:::read_sql
  split_blocks <- amadeusdb::batch_split
  distances <- amadeusdb:::tri_distances
  project <- terra::project
  distance <- terra::distance
  buffer <- terra::buffer
  templates <- character(0)
  location_splits <- 0L
  distance_calls <- 0L
  projection_calls <- 0L
  distance_methods <- character(0)
  buffer_calls <- 0L
  # ----------------------------------------------------------------------------
  testthat::local_mocked_bindings(
    read_sql = function(file) {
      templates <<- c(templates, file)
      read_template(file)
    },
    batch_split = function(df, batch) {
      if (inherits(df, "sf")) location_splits <<- location_splits + 1L
      split_blocks(df, batch)
    },
    tri_distances = function(...) {
      distance_calls <<- distance_calls + 1L
      distances(...)
    },
    .package = "amadeusdb"
  )
  testthat::local_mocked_bindings(
    project = function(...) {
      projection_calls <<- projection_calls + 1L
      project(...)
    },
    distance = function(..., method) {
      distance_methods <<- c(distance_methods, method)
      distance(..., method = method)
    },
    buffer = function(...) {
      buffer_calls <<- buffer_calls + 1L
      buffer(...)
    },
    .package = "terra"
  )
  # ----------------------------------------------------------------------------
  locs <- tri_test_locs("data.frame")[rep(1L, 1001L), ]
  locs$site_id <- sprintf("site_%04d", seq_len(nrow(locs)))
  paths <- tri_test_run(
    output,
    year = 2018:2020,
    locs = locs,
    variables = c("STACK_AIR", "FUGITIVE_AIR"),
    decay_range = c(1000L, 1500L, 10000L, 50000L)
  )
  # ----------------------------------------------------------------------------
  testthat::expect_identical(location_splits, 1L)
  testthat::expect_identical(projection_calls, 0L)
  testthat::expect_identical(distance_calls, 6L)
  testthat::expect_identical(sort(distance_methods), sort(rep(
    c("geo", "haversine"), 6L
  )))
  testthat::expect_identical(buffer_calls, 4L)
  testthat::expect_identical(
    sort(templates),
    sort(c("sedona_tri.sql", "sedona_tri_year.sql", "sedona_tri_empty.sql"))
  )
  testthat::expect_equal(dim(tri_test_collect(paths)), c(3003L, 18L))
  # ----------------------------------------------------------------------------
  # Multiple targets using one C0 share a single extracted source-value column.
  fields <- amadeusdb:::tri_fields(sources[[1]], "STACK_AIR_100", 1000L)
  testthat::expect_identical(names(fields$source), "c0_1")
  testthat::expect_equal(
    fields$source$c0_1, as.data.frame(sources[[1]])$STACK_AIR_100
  )
})

################################################################################
testthat::test_that("sedona_tri; reuse projected locations per source CRS", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_crs_reuse_")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  from <- amadeus::process_tri(
    testthat::test_path("..", "testdata", "tri"), year = 2018L
  )
  sources <- lapply(2018:2021, function(year) {
    source <- if (year %in% 2019:2020) {
      terra::project(from, "EPSG:32617")
    } else {
      from
    }
    # Different WKT labels must reuse both the NAD83 and projected CRS entries.
    original_crs <- terra::crs(source)
    terra::crs(source) <- sub(
      '"[^"]+"', paste0('"Equivalent CRS ', year, '"'), original_crs
    )
    testthat::expect_false(identical(terra::crs(source), original_crs))
    testthat::expect_true(terra::same.crs(source, original_crs))
    source$YEAR <- year
    attr(source, "tri_year") <- year
    attr(source, "tri_target_fields") <- attr(from, "tri_target_fields")
    source
  })
  testthat::local_mocked_bindings(
    process_tri = function(..., year) sources[[year - 2017L]],
    .package = "amadeus"
  )
  # ----------------------------------------------------------------------------
  project <- terra::project
  projection_calls <- 0L
  testthat::local_mocked_bindings(
    project = function(...) {
      projection_calls <<- projection_calls + 1L
      project(...)
    },
    .package = "terra"
  )
  # ----------------------------------------------------------------------------
  ranges <- c(1000L, 10000L)
  locs <- sf::st_transform(tri_test_locs(), 4269L)
  actual <- tri_test_collect(tri_test_run(
    output, year = 2018:2021, locs = locs,
    decay_range = ranges, use_threshold = FALSE
  ))
  testthat::expect_identical(projection_calls, 1L)
  # ----------------------------------------------------------------------------
  for (i in seq_along(sources)) {
    expected <- suppressMessages(amadeus::calculate_tri(
      from = sources[[i]], locs = locs,
      decay_range = ranges, use_threshold = FALSE
    ))
    expected <- as.data.frame(expected[order(expected$site_id), ])
    names(expected)[names(expected) == "time"] <- "year"
    rownames(expected) <- NULL
    yearly <- actual[actual$year == 2017L + i, ]
    rownames(yearly) <- NULL
    testthat::expect_equal(yearly, expected[names(yearly)], tolerance = 1e-10)
  }
})

################################################################################
testthat::test_that("tri_distances; ordering and inclusive thresholds", {
  # ----------------------------------------------------------------------------
  locs <- terra::vect(
    data.frame(x = c(0, 10), y = c(0, 0)),
    geom = c("x", "y"),
    crs = "EPSG:32617"
  )
  # ----------------------------------------------------------------------------
  from <- terra::vect(
    data.frame(x = c(0, 5, 16), y = c(0, 0, 0)),
    geom = c("x", "y"),
    crs = "EPSG:32617"
  )
  # ----------------------------------------------------------------------------
  df <- amadeusdb:::tri_distances(locs, from, 11:12, 21:23, 5)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(
    df,
    data.frame(
      loc_row = c(11L, 11L, 12L),
      source_row = c(21L, 22L, 22L),
      distance = c(0, 5, 5),
      neighbour_distance = c(0, 5, 5)
    )
  )
  # ----------------------------------------------------------------------------
  # Without thresholding only the weighting distance method is needed.
  distance <- terra::distance
  methods <- character(0)
  testthat::local_mocked_bindings(
    distance = function(..., method) {
      methods <<- c(methods, method)
      distance(..., method = method)
    },
    .package = "terra"
  )
  all_pairs <- amadeusdb:::tri_distances(locs, from, 11:12, 21:23, Inf)
  testthat::expect_identical(methods, "haversine")
  testthat::expect_equal(nrow(all_pairs), 6L)
})

################################################################################
testthat::test_that("sedona_tri; SQL formula, cutoff, and missing C0", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_formula_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  from <- terra::vect(
    data.frame(
      x = c(0, 1000, 5000, 5001),
      y = 0,
      STACK_AIR_100 = c(2, 3, 4, 1e6),
      STACK_AIR_200 = c(NA, 5, NA, NA)
    ),
    geom = c("x", "y"),
    crs = "EPSG:32617"
  )
  # ----------------------------------------------------------------------------
  attr(from, "tri_target_fields") <- c("STACK_AIR_100", "STACK_AIR_200")
  # ----------------------------------------------------------------------------
  testthat::local_mocked_bindings(
    process_tri = function(...) from,
    .package = "amadeus"
  )
  # ----------------------------------------------------------------------------
  testthat::local_mocked_bindings(
    tri_distances = function(...) {
      data.frame(
        loc_row = 1L,
        source_row = 1:4,
        distance = c(0, 1000, 5000, 5001),
        neighbour_distance = c(0, 1000, 5001, 5000)
      )
    },
    .package = "amadeusdb"
  )
  # ----------------------------------------------------------------------------
  # Isolate SQL cutoffs from the source geometry prefilter in this formula test.
  testthat::local_mocked_bindings(
    is.related = function(x, ...) rep(TRUE, nrow(x)),
    .package = "terra"
  )
  # ----------------------------------------------------------------------------
  for (threshold in c(TRUE, FALSE)) {
    # --------------------------------------------------------------------------
    df <- tri_test_collect(tri_test_run(
      file.path(output, as.character(threshold)),
      locs = tri_test_locs()[1, ],
      decay_range = c(1000L, 10000L),
      use_threshold = threshold
    ))
    # --------------------------------------------------------------------------
    for (r in c(1000L, 10000L)) {
      # ------------------------------------------------------------------------
      d <- c(0, 1000, 5000, 5001)
      # ------------------------------------------------------------------------
      keep <- !threshold | c(0, 1000, 5001, 5000) <= 5 * r
      # ------------------------------------------------------------------------
      expected <- sum(c(2, 3, 4, 1e6)[keep] * exp(-3 * d[keep] / r))
      # ------------------------------------------------------------------------
      testthat::expect_equal(
        df[[sprintf("STACK_AIR_100_%05d", r)]],
        expected,
        tolerance = 1e-12
      )
      # ------------------------------------------------------------------------
      testthat::expect_equal(
        df[[sprintf("STACK_AIR_200_%05d", r)]],
        5 * exp(-3 * 1000 / r),
        tolerance = 1e-12
      )
    }
  }
})

################################################################################
testthat::test_that("sedona_tri; block indices and totals", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_blocks_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  original <- amadeusdb:::tri_distances
  # ----------------------------------------------------------------------------
  dimensions <- list()
  # ----------------------------------------------------------------------------
  testthat::local_mocked_bindings(
    tri_distances = function(locs, from, ...) {
      # ------------------------------------------------------------------------
      dimensions[[length(dimensions) + 1L]] <<- c(nrow(locs), nrow(from))
      original(locs, from, ...)
    },
    .package = "amadeusdb"
  )
  # ----------------------------------------------------------------------------
  locs <- tri_test_locs("data.frame")[rep(1L, 1001L), ]
  # ----------------------------------------------------------------------------
  locs$site_id <- sprintf("site_%04d", seq_len(nrow(locs)))
  # ----------------------------------------------------------------------------
  df <- tri_test_collect(tri_test_run(
    file.path(output, "locations"),
    locs = locs
  ))
  # ----------------------------------------------------------------------------
  testthat::expect_equal(dimensions, list(c(1000L, 3L), c(1L, 3L)))
  # ----------------------------------------------------------------------------
  testthat::expect_equal(df$site_id, locs$site_id)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(
    df$STACK_AIR_100_01000,
    rep(df$STACK_AIR_100_01000[1], 1001L)
  )

  # ----------------------------------------------------------------------------
  dimensions <- list()
  # ----------------------------------------------------------------------------
  # Use the same geometry and CRS for the location and repeated sources.
  # NAD83/WGS84 datum shifts must not affect this block-aggregation check.
  source_locs <- sf::st_as_sf(
    tri_test_locs("data.frame")[2, ],
    coords = c("lon", "lat"), crs = 4269L
  )
  from <- terra::vect(source_locs)
  from$STACK_AIR_100 <- 2
  from$STACK_AIR_200 <- 3
  # ----------------------------------------------------------------------------
  # Repeating a source makes the expected total exactly proportional to count.
  from <- from[rep(1L, 1001L), ]
  # ----------------------------------------------------------------------------
  attr(from, "tri_target_fields") <- c("STACK_AIR_100", "STACK_AIR_200")
  # ----------------------------------------------------------------------------
  testthat::local_mocked_bindings(
    process_tri = function(...) from,
    .package = "amadeus"
  )
  # ----------------------------------------------------------------------------
  expected <- as.data.frame(from)[1, c("STACK_AIR_100", "STACK_AIR_200")]
  # ----------------------------------------------------------------------------
  df <- tri_test_collect(tri_test_run(
    file.path(output, "sources"),
    locs = source_locs,
    decay_range = 1000L
  ))
  # ----------------------------------------------------------------------------
  testthat::expect_equal(dimensions, list(c(1L, 1000L), c(1L, 1L)))
  # ----------------------------------------------------------------------------
  testthat::expect_equal(as.numeric(df[, -(1:2)]), 1001 * as.numeric(expected))
  # ----------------------------------------------------------------------------
  # Exercise both block axes, retaining one known pair per block.
  dimensions <- list()
  from[nrow(from), "STACK_AIR_100"] <- 2 * expected$STACK_AIR_100
  testthat::local_mocked_bindings(
    tri_distances = function(locs, from, loc_rows, source_rows, ...) {
      dimensions[[length(dimensions) + 1L]] <<- c(nrow(locs), nrow(from))
      data.frame(
        loc_row = loc_rows[1], source_row = source_rows[1],
        distance = 0, neighbour_distance = 0
      )
    },
    .package = "amadeusdb"
  )
  locs <- source_locs[rep(1L, 1001L), ]
  locs$site_id <- sprintf("site_%04d", seq_len(nrow(locs)))
  write_parquet <- sedonadb::sd_write_parquet
  writes <- 0L
  testthat::local_mocked_bindings(
    sd_write_parquet = function(...) {
      writes <<- writes + 1L
      write_parquet(...)
    },
    .package = "sedonadb"
  )
  df <- tri_test_collect(tri_test_run(
    file.path(output, "both"), locs = locs, decay_range = 1000L
  ))
  # ----------------------------------------------------------------------------
  testthat::expect_identical(writes, 2L)
  testthat::expect_equal(
    dimensions,
    list(c(1000L, 1000L), c(1000L, 1L), c(1L, 1000L), c(1L, 1L))
  )
  testthat::expect_equal(
    df$STACK_AIR_100_01000[c(1, 1001)], rep(3 * expected$STACK_AIR_100, 2)
  )
  testthat::expect_true(all(df$STACK_AIR_100_01000[2:1000] == 0))
})

################################################################################
# Batching and location identifiers.
################################################################################
testthat::test_that("sedona_tri; schemas and values agree across batch sizes", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_schemas_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  testthat::expect_warning(
    expected_paths <- tri_test_run(
      file.path(output, "3"), year = 2018:2020, batch = 3L
    ),
    "only one TRI field"
  )
  # ----------------------------------------------------------------------------
  expected <- tri_test_collect(expected_paths)
  # ----------------------------------------------------------------------------
  for (batch in 1:2) {
    # --------------------------------------------------------------------------
    testthat::expect_warning(
      paths <- tri_test_run(
        file.path(output, as.character(batch)), year = 2018:2020, batch = batch
      ),
      "only one TRI field"
    )
    # --------------------------------------------------------------------------
    testthat::expect_equal(tri_test_collect(paths), expected, tolerance = 1e-10)
    # --------------------------------------------------------------------------
    for (path in paths) {
      testthat::expect_identical(names(tri_test_collect(path)), names(expected))
    }
  }
})

################################################################################
testthat::test_that("sedona_tri; batches, changing yearly fields, and resume", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_batches_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  testthat::expect_warning(
    # --------------------------------------------------------------------------
    paths <- tri_test_run(
      output,
      year = c(2020L, 2018L, 2019L, 2018L),
      batch = 2L
    ),
    "only one TRI field"
  )
  # ----------------------------------------------------------------------------
  testthat::expect_equal(
    basename(paths),
    c("tri_2018_2019.parquet", "tri_2020_2020.parquet")
  )
  # ----------------------------------------------------------------------------
  df <- tri_test_collect(paths)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(nrow(df), 9L)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(sort(unique(df$year)), 2018:2020)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(df$STACK_AIR_200_01000[df$year == 2019L], rep(0, 3))
  # ----------------------------------------------------------------------------
  checksum <- tri_test_checksums(paths[1])
  unlink(paths[2], recursive = TRUE)
  # ----------------------------------------------------------------------------
  original <- amadeus::process_tri
  # ----------------------------------------------------------------------------
  years_seen <- integer(0)
  # ----------------------------------------------------------------------------
  testthat::local_mocked_bindings(
    process_tri = function(..., year) {
      # ------------------------------------------------------------------------
      years_seen <<- c(years_seen, year)
      original(..., year = year)
    },
    .package = "amadeus"
  )
  # ----------------------------------------------------------------------------
  resumed <- tri_test_run(output, year = 2018:2020, batch = 2L)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(resumed, paths)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(years_seen, 2020L)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(tri_test_checksums(paths[1]), checksum)
  # ----------------------------------------------------------------------------
  years_seen <- integer(0)
  # ----------------------------------------------------------------------------
  testthat::expect_message(
    tri_test_run(output, year = 2018:2020, batch = 2L),
    "Skipping existing batch"
  )
  # ----------------------------------------------------------------------------
  testthat::expect_length(years_seen, 0L)
})

################################################################################
testthat::test_that("sedona_tri; resume adds new fields to existing batches", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_resume_schema_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  cache_query <- paste0(
    "SELECT value FROM information_schema.df_settings WHERE name = ",
    "'datafusion.runtime.list_files_cache_limit'"
  )
  cache_before <- sedonadb::sd_collect(sedonadb::sd_sql(cache_query))
  # ----------------------------------------------------------------------------
  testthat::expect_warning(
    existing <- tri_test_run(output, year = 2019L),
    "only one TRI field"
  )
  # ----------------------------------------------------------------------------
  original_values <- tri_test_collect(existing)
  original <- amadeus::process_tri
  years_seen <- integer(0)
  # ----------------------------------------------------------------------------
  testthat::local_mocked_bindings(
    process_tri = function(..., year) {
      years_seen <<- c(years_seen, year)
      original(..., year = year)
    },
    .package = "amadeus"
  )
  # ----------------------------------------------------------------------------
  paths <- tri_test_run(output, year = 2019:2020)
  actual <- tri_test_collect(paths)
  testthat::expect_identical(
    sedonadb::sd_collect(sedonadb::sd_sql(cache_query)), cache_before
  )
  # ----------------------------------------------------------------------------
  testthat::expect_equal(years_seen, 2020L)
  testthat::expect_equal(sort(unique(actual$year)), 2019:2020)
  testthat::expect_equal(
    tri_test_collect(existing)[names(original_values)], original_values
  )
  # ----------------------------------------------------------------------------
  missing_fields <- paste0("STACK_AIR_200_", c("01000", "10000", "50000"))
  testthat::expect_true(all(actual[actual$year == 2019L, missing_fields] == 0))
  # ----------------------------------------------------------------------------
  for (path in paths) {
    testthat::expect_identical(names(tri_test_collect(path)), names(actual))
  }
  # ----------------------------------------------------------------------------
  checksums <- tri_test_checksums(paths)
  years_seen <- integer(0)
  tri_test_run(output, year = 2019:2020)
  # ----------------------------------------------------------------------------
  testthat::expect_length(years_seen, 0L)
  testthat::expect_identical(tri_test_checksums(paths), checksums)
})

################################################################################
testthat::test_that("sedona_tri; mixed batches and failed replacements", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_skipped_schema_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  # Separate runs reproduce existing batches with different schemas.
  first <- tri_test_run(output, year = 2018L)
  testthat::expect_warning(
    second <- tri_test_run(output, year = 2019L),
    "only one TRI field"
  )
  paths <- c(first, second)
  # ----------------------------------------------------------------------------
  # Retain a legacy single-file batch beside a dataset with two part files.
  for (path in paths) {
    df <- tri_test_collect(path)
    unlink(path, recursive = TRUE)
    if (path == first) {
      sedonadb::sd_write_parquet(
        sedonadb::as_sedonadb_dataframe(df), path, single_file_output = TRUE
      )
    } else {
      dir.create(path)
      for (i in 1:2) {
        sedonadb::sd_write_parquet(
          sedonadb::as_sedonadb_dataframe(
            df[seq_len(nrow(df)) %% 2 == i - 1, ]
          ),
          file.path(path, paste0("part", i, ".parquet")),
          single_file_output = TRUE
        )
      }
    }
  }
  # ----------------------------------------------------------------------------
  # The fixture replaces files outside SedonaDB; discard its old directory list.
  cache_query <- paste0(
    "SELECT value FROM information_schema.df_settings WHERE name = ",
    "'datafusion.runtime.list_files_cache_limit'"
  )
  cache <- sedonadb::sd_collect(sedonadb::sd_sql(cache_query))$value
  sedonadb::sd_sql("SET datafusion.runtime.list_files_cache_limit = '0'")
  sedonadb::sd_sql(paste0(
    "SET datafusion.runtime.list_files_cache_limit = '", cache, "'"
  ))
  testthat::expect_false(dir.exists(first))
  testthat::expect_length(list.files(second), 2L)
  checksums <- tri_test_checksums(paths)
  testthat::expect_false(anyNA(checksums))
  original_values <- tri_test_collect(second)
  # ----------------------------------------------------------------------------
  testthat::local_mocked_bindings(
    process_tri = function(...) stop("Existing years must not be processed"),
    .package = "amadeus"
  )
  # ----------------------------------------------------------------------------
  read_batch <- amadeusdb::batch_read
  paths_read <- character(0)
  testthat::local_mocked_bindings(
    batch_read = function(path, view, all) {
      paths_read <<- c(paths_read, path)
      read_batch(path, view, all)
    },
    .package = "amadeusdb"
  )
  # ----------------------------------------------------------------------------
  local({
    testthat::local_mocked_bindings(
      batch_write = function(..., parquet) {
        dir.create(parquet)
        writeLines("incomplete output", file.path(parquet, "part.parquet"))
        stop("simulated schema write failure")
      },
      .package = "amadeusdb"
    )
    testthat::expect_error(
      tri_test_run(output, year = 2018:2019),
      "simulated schema write failure"
    )
  })
  # ----------------------------------------------------------------------------
  testthat::expect_identical(tri_test_checksums(paths), checksums)
  testthat::expect_length(
    list.files(output, pattern = "^\\.tri_schema_", all.files = TRUE), 0L
  )
  testthat::expect_identical(paths_read, paths)
  for (view in sprintf("db_tri_batch_%06d", 1:2)) {
    testthat::expect_error(sedonadb::sd_sql(paste("SELECT * FROM", view)))
  }
  # ----------------------------------------------------------------------------
  for (failed_rename in 1:2) {
    paths_read <- character(0)
    local({
      # Fail either the backup or installation; a failed install must roll back.
      renames <- 0L
      align_batches <- amadeusdb:::tri_align_batches
      environment(align_batches) <- list2env(
        list(file.rename = function(from, to) {
          renames <<- renames + 1L
          if (renames == failed_rename) return(FALSE)
          base::file.rename(from, to)
        }),
        parent = environment(align_batches)
      )
      testthat::local_mocked_bindings(
        tri_align_batches = align_batches,
        .package = "amadeusdb"
      )
      testthat::expect_error(
        tri_test_run(output, year = 2018:2019),
        paste0("Could not replace TRI batch after schema alignment: ", second),
        fixed = TRUE
      )
    })
    # --------------------------------------------------------------------------
    testthat::expect_identical(tri_test_checksums(paths), checksums)
    testthat::expect_length(
      list.files(output, pattern = "^\\.tri_schema_", all.files = TRUE), 0L
    )
    testthat::expect_identical(paths_read, paths)
    for (view in sprintf("db_tri_batch_%06d", 1:2)) {
      testthat::expect_error(sedonadb::sd_sql(paste("SELECT * FROM", view)))
    }
  }
  # ----------------------------------------------------------------------------
  paths_read <- character(0)
  testthat::expect_identical(tri_test_run(output, year = 2018:2019), paths)
  testthat::expect_identical(paths_read, paths)
  actual <- tri_test_collect(paths)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(nrow(actual), 6L)
  testthat::expect_equal(
    actual$STACK_AIR_200_01000[actual$year == 2019L], rep(0, 3)
  )
  testthat::expect_equal(
    tri_test_collect(second)[names(original_values)], original_values
  )
  testthat::expect_identical(tri_test_checksums(first), checksums[1])
  testthat::expect_true(dir.exists(second))
  for (view in sprintf("db_tri_batch_%06d", 1:2)) {
    testthat::expect_error(sedonadb::sd_sql(paste("SELECT * FROM", view)))
  }
})

################################################################################
testthat::test_that("tri_align_batches; retain original when rollback fails", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_restore_schema_")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  first <- tri_test_run(output, year = 2018L)
  testthat::expect_warning(
    second <- tri_test_run(output, year = 2019L), "only one TRI field"
  )
  original_values <- tri_test_collect(second)
  # ----------------------------------------------------------------------------
  align_batches <- amadeusdb:::tri_align_batches
  renames <- 0L
  backup <- NULL
  environment(align_batches) <- list2env(
    list(file.rename = function(from, to) {
      renames <<- renames + 1L
      if (renames > 1L) return(FALSE)
      backup <<- to
      base::file.rename(from, to)
    }),
    parent = environment(align_batches)
  )
  # ----------------------------------------------------------------------------
  testthat::expect_error(
    align_batches(c(first, second), "site_id"),
    "Could not restore TRI batch; original retained at:"
  )
  testthat::expect_true(dir.exists(backup))
  testthat::expect_equal(tri_test_collect(backup), original_values)
  testthat::expect_identical(
    list.files(
      output, pattern = "^\\.tri_schema_", all.files = TRUE, full.names = TRUE
    ),
    backup
  )
  # ----------------------------------------------------------------------------
  # Recreate an older single-file batch and verify successful migration.
  sedonadb::sd_write_parquet(
    sedonadb::as_sedonadb_dataframe(original_values), second,
    single_file_output = TRUE
  )
  testthat::expect_false(dir.exists(second))
  amadeusdb:::tri_align_batches(c(first, second), "site_id")
  testthat::expect_true(dir.exists(second))
  testthat::expect_equal(
    tri_test_collect(second)[names(original_values)], original_values
  )
})

################################################################################
testthat::test_that("sedona_tri; no neighbours and repeated/quoted IDs", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_keys_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  locs <- tri_test_locs("data.frame")
  # ----------------------------------------------------------------------------
  locs <- rbind(locs, data.frame(site_id = "far", lon = -100, lat = 45))
  # ----------------------------------------------------------------------------
  actual <- tri_test_collect(tri_test_run(
    file.path(output, "far"),
    locs = locs
  ))
  # ----------------------------------------------------------------------------
  testthat::expect_equal(
    as.numeric(actual[actual$site_id == "far", -(1:2)]),
    rep(0, 6)
  )
  # ----------------------------------------------------------------------------
  all_far <- tri_test_collect(tri_test_run(
    file.path(output, "all_far"),
    locs = locs[4, ],
    decay_range = 1000L
  ))
  # ----------------------------------------------------------------------------
  testthat::expect_equal(as.numeric(all_far[, -(1:2)]), c(0, 0))
  # ----------------------------------------------------------------------------
  locs <- locs[c(1, 1), ]
  # ----------------------------------------------------------------------------
  names(locs)[1] <- 'Site "{key}"'
  # ----------------------------------------------------------------------------
  paths <- tri_test_run(
    file.path(output, "quoted"),
    locs = locs,
    locs_id = 'Site "{key}"'
  )
  # ----------------------------------------------------------------------------
  df <- sedonadb::sd_collect(sedonadb::sd_read_parquet(paths))
  # ----------------------------------------------------------------------------
  testthat::expect_equal(nrow(df), 1L)
  # ----------------------------------------------------------------------------
  testthat::expect_identical(df[[1]], "b")
  # ----------------------------------------------------------------------------
  testthat::expect_equal(
    as.numeric(df[, -(1:2)]),
    2 * as.numeric(actual[actual$site_id == "b", -(1:2)])
  )
  # ----------------------------------------------------------------------------
  # Repeated IDs in different blocks still produce one row per ID, including
  # zero-valued sites. The same global buffers serve both blocks.
  locs <- tri_test_locs("data.frame")[rep(1L, 1001L), ]
  locs <- rbind(locs, data.frame(site_id = "far", lon = -100, lat = 45))
  repeated <- tri_test_collect(tri_test_run(
    file.path(output, "repeated_blocks"), locs = locs
  ))
  testthat::expect_identical(repeated$site_id, c("b", "far"))
  testthat::expect_equal(
    as.numeric(repeated[1, -(1:2)]),
    1001 * as.numeric(actual[actual$site_id == "b", -(1:2)]),
    tolerance = 1e-10
  )
  testthat::expect_true(all(repeated[2, -(1:2)] == 0))
  # ----------------------------------------------------------------------------
  # A separate block containing only distant sites must not repeat other sites.
  locs$site_id <- sprintf("site_%04d", seq_len(nrow(locs)))
  locs$lon[1001:1002] <- -100
  locs$lat[1001:1002] <- 45
  empty_block <- tri_test_collect(tri_test_run(
    file.path(output, "empty_block"), locs = locs
  ))
  testthat::expect_identical(empty_block$site_id, locs$site_id)
  testthat::expect_true(all(empty_block[1001:1002, -(1:2)] == 0))
})

################################################################################
# Failure cases.
################################################################################
testthat::test_that("tri_fields; reject missing targets and nonnumeric C0", {
  # ----------------------------------------------------------------------------
  from <- amadeus::process_tri(
    testthat::test_path("..", "testdata", "tri"), year = 2018L
  )
  # ----------------------------------------------------------------------------
  # A source with only reporting metadata has no covariates to aggregate.
  metadata_only <- from[, c("YEAR", "LONGITUDE", "LATITUDE")]
  attr(metadata_only, "tri_target_fields") <- NULL
  testthat::expect_error(
    amadeusdb:::tri_fields(metadata_only, C0 = NULL, decay_range = 1000L),
    "No TRI target fields found in `from`.", fixed = TRUE
  )
  # ----------------------------------------------------------------------------
  # A valid C0 column name does not guarantee numeric source values.
  from$chemical_name <- "benzene"
  testthat::expect_error(
    amadeusdb:::tri_fields(from, C0 = "chemical_name", decay_range = 1000L),
    "TRI source-value columns selected by `C0` must be numeric.", fixed = TRUE
  )
})

################################################################################
testthat::test_that("sedona_tri; C0 inference and validation failures", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_errors_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  testthat::expect_warning(
    tri_test_run(file.path(output, "inferred"), chemical = "benzene"),
    "only one TRI field"
  )
  # ----------------------------------------------------------------------------
  for (args in list(
    list(year = numeric()),
    list(year = NA_real_),
    list(year = 2018.5),
    list(decay_range = numeric()),
    list(decay_range = 0),
    list(decay_range = NA_real_),
    list(decay_range = Inf),
    list(decay_range = 1.5),
    list(use_threshold = NA),
    list(batch = 2),
    list(batch = 0L),
    list(batch = c(1L, 2L)),
    list(C0 = ""),
    list(C0 = NA_character_),
    list(C0 = "missing"),
    list(C0 = rep("STACK_AIR_100", 3)),
    list(variables = ""),
    list(variables = "missing"),
    list(chemical = "missing"),
    list(ignore_case = NA),
    list(locs_id = "missing"),
    list(radius = -1),
    list(industry_group = "missing")
  )) {
    # --------------------------------------------------------------------------
    testthat::expect_error(do.call(
      tri_test_run,
      c(list(output = file.path(output, "invalid")), args)
    ))
  }
  # ----------------------------------------------------------------------------
  # Character-vector assertions accept blank strings, including mixed selectors.
  for (chemical in list("", " \t\n", c("benzene", " "))) {
    testthat::expect_error(
      tri_test_run(file.path(output, "blank_chemical"), chemical = chemical),
      "`chemical` cannot be empty.", fixed = TRUE
    )
  }
  # ----------------------------------------------------------------------------
  # Supply an existing column so validation reaches the reserved-name check.
  locs <- tri_test_locs()
  names(locs)[names(locs) == "site_id"] <- "year"
  testthat::expect_error(
    tri_test_run(
      file.path(output, "reserved_id"), locs = locs, locs_id = "year"
    ),
    "`locs_id` must differ from `year`.", fixed = TRUE
  )
  # ----------------------------------------------------------------------------
  # Location identifiers must also differ from generated covariate names.
  locs <- tri_test_locs()
  names(locs)[names(locs) == "site_id"] <- "STACK_AIR_100_01000"
  testthat::expect_error(
    tri_test_run(
      file.path(output, "covariate_id"),
      locs = locs, locs_id = "STACK_AIR_100_01000", decay_range = 1000L
    ),
    "`locs_id` must differ from TRI output columns.", fixed = TRUE
  )
  # ----------------------------------------------------------------------------
  testthat::expect_error(
    tri_test_run(file.path(output, "no_year"), year = 2017),
    "No TRI rows"
  )
})

################################################################################
# Cleanup.
################################################################################
testthat::test_that("sedona_tri; views are cleaned after success and failure", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_cleanup_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  tri_test_run(file.path(output, "ok"))
  # ----------------------------------------------------------------------------
  for (view in c(
    "db_locs",
    "db_tri",
    "db_tri_distance",
    "db_tri_locs",
    "db_tri_year",
    "db_tri_distance_000001"
  )) {
    # --------------------------------------------------------------------------
    testthat::expect_error(sedonadb::sd_sql(paste("SELECT * FROM", view)))
  }
  # ----------------------------------------------------------------------------
  testthat::local_mocked_bindings(
    sd_write_parquet = function(...) {
      stop("simulated write failure")
    },
    .package = "sedonadb"
  )
  # ----------------------------------------------------------------------------
  testthat::expect_error(
    tri_test_run(file.path(output, "fail")),
    "simulated write failure"
  )
  # ----------------------------------------------------------------------------
  for (view in c(
    "db_locs", "db_tri", "db_tri_distance", "db_tri_locs",
    "db_tri_year", "db_tri_distance_000001"
  )) {
    # --------------------------------------------------------------------------
    testthat::expect_error(sedonadb::sd_sql(paste("SELECT * FROM", view)))
  }
})

################################################################################
testthat::test_that("sedona_tri; stream blocks and restore SQL settings", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_stream_")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  query <- paste0(
    "SELECT value FROM information_schema.df_settings WHERE name = ",
    "'datafusion.execution.target_partitions'"
  )
  previous <- sedonadb::sd_collect(sedonadb::sd_sql(query))$value
  reader_query <- paste0(
    "SELECT value FROM information_schema.df_settings WHERE name = ",
    "'datafusion.execution.parquet.schema_force_view_types'"
  )
  reader_before <- sedonadb::sd_collect(sedonadb::sd_sql(reader_query))
  on.exit(sedonadb::sd_sql(paste0(
    "SET datafusion.execution.target_partitions = '", previous, "'"
  )), add = TRUE)
  locs <- tri_test_locs("data.frame")[rep(1L, 1001L), ]
  locs$site_id <- sprintf("site_%04d", seq_len(nrow(locs)))
  write_parquet <- sedonadb::sd_write_parquet
  distances <- amadeusdb:::tri_distances
  # ----------------------------------------------------------------------------
  for (partitions in c(16L, 2L)) {
    sedonadb::sd_sql(paste0(
      "SET datafusion.execution.target_partitions = '", partitions, "'"
    ))
    local({
      writes <- 0L
      output_case <- file.path(output, as.character(partitions))
      testthat::local_mocked_bindings(
        tri_distances = function(locs, from, loc_rows, ...) {
          # The previous location block has reached disk before the next starts.
          if (loc_rows[1] > 1000L) {
            testthat::expect_identical(writes, 1L)
            testthat::expect_error(sedonadb::sd_sql(
              "SELECT * FROM db_tri_distance_000001"
            ))
          }
          distances(locs, from, loc_rows, ...)
        },
        .package = "amadeusdb"
      )
      testthat::local_mocked_bindings(
        sd_write_parquet = function(...) {
          writes <<- writes + 1L
          testthat::expect_identical(
            sedonadb::sd_collect(sedonadb::sd_sql(query))$value,
            as.character(min(8L, partitions))
          )
          testthat::expect_false(file.exists(
            file.path(output_case, "tri_2018_2018.parquet")
          ))
          result <- write_parquet(...)
          if (partitions == 2L && writes == 2L) stop("interrupted block write")
          result
        },
        .package = "sedonadb"
      )
      if (partitions == 16L) {
        paths <- tri_test_run(output_case, locs = locs)
        testthat::expect_equal(nrow(tri_test_collect(paths)), 1001L)
        testthat::expect_length(list.files(paths), 2L)
      } else {
        testthat::expect_error(
          tri_test_run(output_case, locs = locs), "interrupted block write"
        )
        testthat::expect_length(list.files(
          output_case, all.files = TRUE, no.. = TRUE
        ), 0L)
      }
      testthat::expect_identical(writes, 2L)
      testthat::expect_identical(
        sedonadb::sd_collect(sedonadb::sd_sql(query))$value,
        as.character(partitions)
      )
      testthat::expect_identical(
        sedonadb::sd_collect(sedonadb::sd_sql(reader_query)), reader_before
      )
    })
  }
})

################################################################################
testthat::test_that("sedona_tri; failed batch moves clean up and allow retry", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_move_failure_")
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  locs <- tri_test_locs("data.frame")[rep(1L, 1001L), ]
  locs$site_id <- sprintf("site_%04d", seq_len(nrow(locs)))
  expected <- tri_test_collect(tri_test_run(
    file.path(output, "expected"), locs = locs
  ))
  # ----------------------------------------------------------------------------
  for (failed_rename in 1:2) {
    output_case <- file.path(output, as.character(failed_rename))
    parquet <- file.path(output_case, "tri_2018_2018.parquet")
    local({
      renames <- 0L
      extract_tri <- amadeusdb::sedona_tri
      environment(extract_tri) <- list2env(
        list(file.rename = function(from, to) {
          renames <<- renames + 1L
          if (renames == failed_rename) {
            moved <- rep(FALSE, length(from))
            # Assembly can fail after one block has already moved successfully.
            if (length(from) > 1L) {
              moved[1] <- base::file.rename(from[1], to[1])
              testthat::expect_true(moved[1])
            }
            return(moved)
          }
          base::file.rename(from, to)
        }),
        parent = environment(extract_tri)
      )
      testthat::local_mocked_bindings(
        sedona_tri = extract_tri,
        .package = "amadeusdb"
      )
      testthat::expect_error(
        tri_test_run(output_case, locs = locs),
        paste0(
          "Could not ", c("assemble", "install")[failed_rename],
          " TRI batch: ", parquet
        ),
        fixed = TRUE
      )
      testthat::expect_identical(renames, failed_rename)
    })
    # --------------------------------------------------------------------------
    # Neither a final output nor partially assembled staging files may remain.
    testthat::expect_false(file.exists(parquet))
    testthat::expect_length(list.files(
      output_case, all.files = TRUE, no.. = TRUE
    ), 0L)
    testthat::expect_error(sedonadb::sd_sql("SELECT * FROM db_locs"))
    # --------------------------------------------------------------------------
    # A retry must calculate and publish the same complete result.
    actual <- tri_test_collect(tri_test_run(output_case, locs = locs))
    testthat::expect_equal(actual, expected, tolerance = 1e-10)
  }
})

################################################################################
# Annual joins.
################################################################################
testthat::test_that("sedona_tri; outputs join directly as annual covariates", {
  # ----------------------------------------------------------------------------
  output <- tempfile("tri_annual_")
  # ----------------------------------------------------------------------------
  on.exit(unlink(output, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  testthat::expect_warning(
    paths <- tri_test_run(file.path(output, "tri"), year = c(2018L, 2020L)),
    "only one TRI field"
  )
  # ----------------------------------------------------------------------------
  observations <- data.frame(
    row_id = 1:4,
    site_id = c("b", "b", "a", "a"),
    time = as.POSIXct(
      c("2018-06-01", "2020-06-01", "2019-06-01", "2017-06-01"), tz = "UTC"
    )
  )
  # ----------------------------------------------------------------------------
  input <- file.path(output, "observations.parquet")
  # ----------------------------------------------------------------------------
  sedonadb::sd_write_parquet(
    sedonadb::as_sedonadb_dataframe(observations),
    input,
    single_file_output = TRUE
  )
  # ----------------------------------------------------------------------------
  joined <- amadeusdb::join_covariates(
    input = input,
    output = file.path(output, "joined"),
    annual = list(tri = paths),
    na_omit = FALSE,
    prefix = TRUE
  )
  # ----------------------------------------------------------------------------
  actual <- sedonadb::sd_collect(sedonadb::sd_read_parquet(joined))
  # ----------------------------------------------------------------------------
  actual <- actual[order(actual$row_id), ]
  # ----------------------------------------------------------------------------
  expected <- tri_test_collect(paths)
  rows <- match(
    paste(observations$site_id, format(observations$time, "%Y")),
    paste(expected$site_id, expected$year)
  )
  # ----------------------------------------------------------------------------
  testthat::expect_equal(actual$row_id, observations$row_id)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(actual$time, observations$time)
  # ----------------------------------------------------------------------------
  testthat::expect_equal(
    actual$annual_tri_STACK_AIR_100_01000,
    expected$STACK_AIR_100_01000[rows]
  )
  # ----------------------------------------------------------------------------
  testthat::expect_equal(
    actual$annual_tri_STACK_AIR_200_01000,
    expected$STACK_AIR_200_01000[rows]
  )
})
