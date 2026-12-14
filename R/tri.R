################################################################################
#' Calculate annual TRI exponential-decay covariates with SedonaDB
#'
#' @description
#' Prepare annual TRI releases with [amadeus::process_tri()], calculate shared
#' location-to-source distances, and aggregate exponentially decaying source
#' values in SQL. Write annual results to Parquet batches.
#'
#' @param year numeric. Non-empty vector of whole reporting years between 1950
#'   and the current year, inclusive. A single year, two endpoints, or a longer
#'   vector may be supplied in any order; repeated years are accepted. Every
#'   year from the minimum to the maximum is processed, including intervening
#'   years. For example, `c(2020L, 2018L)` processes `2018:2020`.
#' @param input character(1). Directory containing local TRI CSV files accepted
#'   by [amadeus::process_tri()].
#' @param output character(1). Output directory, created recursively if needed.
#' @param locs sf, SpatVector, or data.frame. Locations accepted by
#'   [prepare_locs()]. Data frames require longitude/latitude columns `lon`
#'   and `lat`; spatial objects require a CRS.
#' @param locs_id character(1). Location identifier column. Defaults to
#'   `"site_id"`. Repeated identifiers are aggregated together.
#' @param decay_range numeric. Positive whole decay ranges in metres, default
#'   `c(1000L, 10000L, 50000L)`. Duplicates are removed.
#' @param C0 NULL or character. Source-value columns as in
#'   [amadeus::calculate_tri()]. NULL uses each target field's own values;
#'   a single column is reused for all targets; otherwise supply one column
#'   per target field in target-field order. One target with NULL warns.
#' @param use_threshold logical(1). If TRUE, include distances at most five
#'   times each decay range. FALSE includes all source points.
#' @param variables,chemical,industry_group,ignore_case Selection arguments
#'   passed to [amadeus::process_tri()].
#' @param radius numeric(1). Optional location buffer passed to
#'   [prepare_locs()]. Default `0` leaves the supplied geometries unchanged.
#' @param batch integer(1). Reporting years per output file, default `1L`.
#'
#' @details
#' Requested years are expanded to an ascending inclusive sequence before
#' validation and batching. Source data must be available for every year in
#' that sequence; a missing year raises an error from [amadeus::process_tri()].
#'
#' Each covariate is `sum(C0 * exp(-3 * distance / decay_range))`, ignoring
#' missing source values. Distances use [terra::distance()] with locations
#' transformed to the source CRS, matching [amadeus::calculate_tri()]. Each
#' location/source pair is measured only once per year, in blocks of at most
#' 1,000 locations and 1,000 sources. The same distances serve every target
#' field and decay range. When thresholding, pairs beyond the largest cutoff
#' are discarded; SQL applies the individual cutoffs and sums contributions.
#' No full location-by-source distance matrix is retained.
#'
#' Points, polygons, and multipolygons are supported. Distances are to the
#' supplied geometry, not its centroid. Locations without contributing
#' sources receive zero. Every covariate, including non-air releases, receives
#' a five-digit decay-range suffix. This avoids the ambiguous unsuffixed
#' non-air columns currently returned by `calculate_tri()` for multiple ranges.
#'
#' Output files are named `tri_<first_year>_<last_year>.parquet`. Existing
#' batches are skipped before source processing. Use a new output directory
#' when changing locations or calculation arguments. Within a batch, fields
#' absent from a reporting year are filled with zero. Different batches may
#' have different chemical/industry columns when source coverage changes.
#'
#' @return Invisibly, absolute Parquet paths, including skipped batches.
#'   Each file contains `locs_id`, integer reporting `year`, and numeric
#'   columns named `sprintf("%s_%05d", target_field, decay_range)`. The `year`
#'   key can be used directly with `join_covariates(annual = ...)`; it
#'   corresponds to `time` in [amadeus::calculate_tri()] results.
#' @note Uses the default SedonaDB context and temporary views prefixed with
#'   `db_tri`, plus `db_locs`. Existing views with these names may be replaced.
#' @seealso [amadeus::calculate_tri()], [amadeus::sum_edc()], [prepare_locs()],
#'   [join_covariates()]
#' @examples
#' \dontrun{
#' files <- sedona_tri(
#'   year = 2018:2020, input = "data/tri", output = "covariates/tri",
#'   locs = data.frame(site_id = "001", lon = -78.90, lat = 35.97),
#'   variables = c("STACK_AIR", "FUGITIVE_AIR"),
#'   decay_range = c(1000L, 10000L)
#' )
#' }
#' @export
sedona_tri <- function(
  year,
  input,
  output,
  locs,
  locs_id = "site_id",
  decay_range = c(1000L, 10000L, 50000L),
  C0 = NULL,
  use_threshold = TRUE,
  variables = "STACK_AIR",
  chemical = NULL,
  industry_group = c(
    "none",
    "industry_sector",
    "industry_sector_code",
    "both"
  ),
  ignore_case = TRUE,
  radius = 0,
  batch = 1L
) {
  # ----------------------------------------------------------------------------
  # Prepare extraction locations (internal checks for arguments).
  sf_locs <- amadeusdb::prepare_locs(
    locs = locs,
    locs_id = locs_id,
    crs = .amadeusdb$list_crs$geos$crs,
    radius = radius
  )
  # ----------------------------------------------------------------------------
  # Check `years` and generate sequence.
  int_years <- sequence_years(year)
  # ----------------------------------------------------------------------------
  # Check common arguments.
  amadeusdb::check_arguments(
    locs = sf_locs,
    year = int_years,
    input = input,
    output = output,
    batch = batch,
    raster = FALSE
  )
  # ----------------------------------------------------------------------------
  # Check TRI-specific arguments.
  checkmate::assert_numeric(
    decay_range,
    lower = 1,
    min.len = 1L,
    any.missing = FALSE,
    finite = TRUE
  )
  if (
    any(decay_range != trunc(decay_range)) ||
      any(decay_range > .Machine$integer.max)
  ) {
    stop("`decay_range` must contain positive whole metre values.")
  }
  decay_range <- sort(unique(as.integer(decay_range)))
  checkmate::assert_flag(use_threshold)
  checkmate::assert_flag(ignore_case)
  checkmate::assert_character(variables, min.len = 1L, any.missing = FALSE)
  if (any(!nzchar(trimws(variables)))) {
    stop("`variables` cannot be empty.")
  }
  if (!is.null(chemical)) {
    checkmate::assert_character(chemical, min.len = 1L, any.missing = FALSE)
    if (any(!nzchar(trimws(chemical)))) stop("`chemical` cannot be empty.")
  }
  if (!is.null(C0)) {
    checkmate::assert_character(C0, min.len = 1L, any.missing = FALSE)
    if (any(!nzchar(trimws(C0)))) stop("`C0` cannot be empty.")
  }
  industry_group <- match.arg(industry_group)
  if (locs_id == "year") {
    stop("`locs_id` must differ from `year`.")
  }
  # ----------------------------------------------------------------------------
  # Preserve batch membership when resuming a partially completed run.
  df_years <- data.frame(time = int_years)
  # ----------------------------------------------------------------------------
  # Split all source rows before checking outputs to preserve batch membership.
  list_batch <- amadeusdb::batch_split(df_years, batch)
  # ----------------------------------------------------------------------------
  # Generate .parquet paths for every batch, including existing outputs.
  chr_parquet <- amadeusdb::batch_prep(
    df_years,
    list_batch,
    output,
    source = "tri"
  )
  # ----------------------------------------------------------------------------
  # Check outputs before reading CSV contents or registering database views.
  lgl_skip <- vapply(chr_parquet, amadeusdb::batch_skip, logical(1))
  if (all(lgl_skip)) {
    return(invisible(chr_parquet))
  }
  # ----------------------------------------------------------------------------
  # Identify which batches need execution.
  int_pending <- which(!lgl_skip)
  # ----------------------------------------------------------------------------
  # Keep user identifiers separate from internal row indices.
  locs_id_sql <- amadeusdb::quote_sql(locs_id)
  chr_row <- make.unique(c(locs_id, "tri_locs_row"))[2]
  sf_register <- sf_locs[, locs_id, drop = FALSE]
  sf_register[[chr_row]] <- seq_len(nrow(sf_locs))
  # ----------------------------------------------------------------------------
  # Initiate database cleanup upon exit.
  chr_views <- character(0)
  on.exit(amadeusdb::cleanup_views(chr_views), add = TRUE)
  # ----------------------------------------------------------------------------
  # Register the extraction point data object in the SedonaDB session ! once !.
  amadeusdb::register_locs(sf_register)
  chr_views <- c(chr_views, "db_locs")
  # ----------------------------------------------------------------------------
  for (b in int_pending) {
    # --------------------------------------------------------------------------
    message("Processing batch ", b, "/", length(list_batch))
    # --------------------------------------------------------------------------
    # Extract batch years, set database names, and initiate year batch list.
    int_yearsbatch <- df_years$time[list_batch[[b]]]
    chr_annual <- sprintf("db_tri_year_%04d", int_yearsbatch)
    list_columns <- vector("list", length(int_yearsbatch))
    for (i in seq_along(int_yearsbatch)) {
      # ------------------------------------------------------------------------
      # Import TRI data with core `amadeus`` function.
      from <- amadeus::process_tri(
        path = input,
        year = int_yearsbatch[i],
        variables = variables,
        chemical = chemical,
        industry_group = industry_group,
        ignore_case = ignore_case
      )
      list_fields <- tri_fields(from, C0, decay_range)
      chr_columns <- list_fields$columns
      if (locs_id %in% chr_columns || "year" %in% chr_columns) {
        stop("TRI output columns must differ from location and time keys.")
      }
      list_columns[[i]] <- chr_columns
      # --------------------------------------------------------------------------
      # Store each C0 vector once, separate from the shared distance table.
      df_source <- as.data.frame(from)[, list_fields$c0, drop = FALSE]
      names(df_source) <- paste0("c0_", seq_along(list_fields$c0))
      df_source$source_row <- seq_len(nrow(from))
      sedonadb::sd_to_view(
        sedonadb::as_sedonadb_dataframe(df_source),
        "db_tri",
        overwrite = TRUE
      )
      chr_views <- unique(c(chr_views, "db_tri"))
      vect_locs <- terra::project(terra::vect(sf_locs), terra::crs(from))
      sql_tri <- amadeusdb::glue_sql(
        "sedona_tri.sql",
        list(
          locs_id_sql = locs_id_sql,
          locs_row_sql = amadeusdb::quote_sql(chr_row),
          sql_sums = list_fields$sql
        )
      )
      list_locs <- amadeusdb::batch_split(
        data.frame(row = seq_len(nrow(sf_locs))),
        1000L
      )
      list_sources <- amadeusdb::batch_split(df_source, 1000L)
      chr_parts <- character(0)
      for (l in list_locs) {
        for (s in list_sources) {
          # One distance calculation per block, shared across fields/ranges.
          df_distance <- tri_distances(
            vect_locs[l, ],
            from[s, ],
            l,
            s,
            if (use_threshold) 5 * max(decay_range) else Inf
          )
          if (!nrow(df_distance)) {
            next
          }
          sedonadb::sd_to_view(
            sedonadb::as_sedonadb_dataframe(df_distance),
            "db_tri_distance",
            overwrite = TRUE
          )
          chr_views <- unique(c(chr_views, "db_tri_distance"))
          chr_part <- sprintf("db_tri_part_%06d", length(chr_parts) + 1L)
          chr_views <- amadeusdb::compute_view(
            sql_tri,
            params = c(list(as.integer(use_threshold)), as.list(decay_range)),
            view = chr_part,
            all = chr_views
          )
          chr_parts <- c(chr_parts, chr_part)
        }
      }
      # ------------------------------------------------------------------------
      # Retain every location, including locations with no neighbours.
      sql_columns <- amadeusdb::quote_sql(chr_columns)
      sql_totals <- paste0(
        "COALESCE(SUM(p.",
        sql_columns,
        "), 0.0) AS ",
        sql_columns,
        collapse = ", "
      )
      if (length(chr_parts)) {
        sql_parts <- paste(
          paste0("SELECT * FROM ", chr_parts),
          collapse = " UNION ALL "
        )
        sql_year <- paste0(
          "SELECT l.",
          locs_id_sql,
          ", CAST($1 AS INTEGER) AS year, ",
          sql_totals,
          " FROM (SELECT DISTINCT ",
          locs_id_sql,
          " FROM db_locs) l LEFT JOIN (",
          sql_parts,
          ") p ON l.",
          locs_id_sql,
          " IS NOT DISTINCT FROM p.",
          locs_id_sql,
          " GROUP BY l.",
          locs_id_sql
        )
      } else {
        sql_year <- paste0(
          "SELECT DISTINCT ",
          locs_id_sql,
          ", CAST($1 AS INTEGER) AS year, ",
          paste0("CAST(0 AS DOUBLE) AS ", sql_columns, collapse = ", "),
          " FROM db_locs"
        )
      }
      chr_views <- amadeusdb::compute_view(
        sql_year,
        list(int_yearsbatch[i]),
        chr_annual[i],
        chr_views
      )
      chr_views <- amadeusdb::batch_drop(chr_views, chr_parts)
    }
    # --------------------------------------------------------------------------
    # Align yearly schemas when chemicals or industries vary within a batch.
    chr_columns <- unique(unlist(list_columns, use.names = FALSE))
    for (i in seq_along(chr_annual)) {
      chr_missing <- setdiff(chr_columns, list_columns[[i]])
      if (length(chr_missing)) {
        sql_fill <- paste0(
          "SELECT *, ",
          paste0(
            "CAST(0 AS DOUBLE) AS ",
            amadeusdb::quote_sql(chr_missing),
            collapse = ", "
          ),
          " FROM ",
          chr_annual[i]
        )
        # ----------------------------------------------------------------------
        # Compute the spatial join.
        chr_views <- amadeusdb::compute_view(
          sql_fill,
          list(),
          chr_annual[i],
          chr_views
        )
      }
    }
    # --------------------------------------------------------------------------
    # Write batch .parquet.
    amadeusdb::batch_write(
      locs_id = locs_id_sql,
      time_id = "year",
      columns = paste(amadeusdb::quote_sql(chr_columns), collapse = ", "),
      views = chr_annual,
      parquet = chr_parquet[b],
      single = TRUE
    )
    # --------------------------------------------------------------------------
    # Remove hourly views now represented by the registered batch.
    chr_views <- amadeusdb::batch_drop(chr_views, chr_annual)
  }
  # ----------------------------------------------------------------------------
  # Return parquet file out paths.
  invisible(chr_parquet)
}

################################################################################
# Resolve calculate_tri() target/C0 semantics and build all SQL aggregates.
tri_fields <- function(
  from,
  C0,
  decay_range
) {
  chr_fields <- attr(from, "tri_target_fields")
  if (!length(chr_fields)) {
    chr_fields <- setdiff(names(from), c("YEAR", "LONGITUDE", "LATITUDE"))
  }
  if (!length(chr_fields)) {
    stop("No TRI target fields found in `from`.")
  }
  checkmate::assert_subset(chr_fields, names(from))
  if (is.null(C0)) {
    if (length(chr_fields) == 1L) {
      warning(
        "`C0` is NULL and only one TRI field is available; using `",
        chr_fields,
        "` as source values."
      )
    }
    chr_c0 <- chr_fields
  } else {
    checkmate::assert_subset(C0, names(from))
    if (!length(C0) %in% c(1L, length(chr_fields))) {
      stop("`C0` must have length 1 or match the number of TRI target fields.")
    }
    chr_c0 <- rep(C0, length.out = length(chr_fields))
  }
  df_values <- as.data.frame(from)[, chr_c0, drop = FALSE]
  if (!all(vapply(df_values, is.numeric, logical(1)))) {
    stop("TRI source-value columns selected by `C0` must be numeric.")
  }
  df_terms <- expand.grid(
    field = seq_along(chr_fields),
    range = seq_along(decay_range)
  )
  chr_columns <- sprintf(
    "%s_%05d",
    chr_fields[df_terms$field],
    decay_range[df_terms$range]
  )
  checkmate::assert_character(chr_columns, unique = TRUE)
  chr_parameter <- paste0("CAST($", df_terms$range + 1L, " AS DOUBLE)")
  chr_sql <- paste0(
    "COALESCE(SUM(CASE WHEN NOT CAST($1 AS BOOLEAN) OR d.distance <= 5 * ",
    chr_parameter,
    " THEN s.c0_",
    df_terms$field,
    " * EXP(-3.0 * d.distance / ",
    chr_parameter,
    ") ELSE 0.0 END), 0.0) AS ",
    amadeusdb::quote_sql(chr_columns)
  )
  list(
    c0 = chr_c0,
    columns = chr_columns,
    sql = paste(chr_sql, collapse = ",\n")
  )
}

################################################################################
# Return a bounded block of distances, with stable global row indices.
tri_distances <- function(
  locs,
  from,
  loc_rows,
  source_rows,
  threshold
) {
  dbl_distance <- as.vector(terra::distance(locs, from))
  int_keep <- which(is.finite(dbl_distance) & dbl_distance <= threshold)
  data.frame(
    loc_row = loc_rows[(int_keep - 1L) %% length(loc_rows) + 1L],
    source_row = source_rows[(int_keep - 1L) %/% length(loc_rows) + 1L],
    distance = dbl_distance[int_keep]
  )
}
