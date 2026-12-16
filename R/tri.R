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
#' @param use_threshold logical(1). If TRUE, apply the source buffer prefilter
#'   and `"geo"` neighbour cutoff at five times each decay range, as in
#'   [amadeus::calculate_tri()]. FALSE includes all source points.
#' @param variables,chemical,industry_group,ignore_case Selection arguments
#'   passed to [amadeus::process_tri()].
#' @param radius numeric(1). Optional location buffer passed to
#'   [prepare_locs()]. Default `0` leaves the supplied geometries unchanged.
#' @param batch integer(1). Reporting years per output dataset, default `1L`.
#'
#' @details
#' Requested years are expanded to an ascending inclusive sequence before
#' validation and batching. Source data must be available for every year in
#' that sequence; a missing year raises an error from [amadeus::process_tri()].
#'
#' Each covariate is `sum(C0 * exp(-3 * distance / decay_range))`, ignoring
#' missing source values. Locations are transformed directly to NAD83
#' (`EPSG:4269`) by [prepare_locs()], matching the CRS assigned by
#' [amadeus::process_tri()], before any optional buffering. Neighbour selection
#' uses [terra::distance()] with `method = "geo"`; exponential-decay weights
#' use `method = "haversine"`, matching the methods used by the current
#' [amadeus::calculate_tri()]. Each method is calculated once per block each
#' year, with at most 1,000 locations and 1,000 sources. The same
#' distances serve every target field and decay range. Without thresholding,
#' only weighting distances are calculated. When thresholding, pairs beyond the
#' largest neighbour cutoff are discarded; SQL applies each range's neighbour
#' cutoff and source eligibility before summing contributions.
#' No full location-by-source distance matrix is retained.
#' Location blocks, SQL templates, and query parameters are prepared once per
#' call. Projected location blocks, polygon centroids, and source-selection
#' buffers are prepared once per distinct source CRS. Equivalent definitions
#' share cached geometry even when their WKT text differs. Each range's buffers
#' use all extraction locations. Source eligibility is checked once per year
#' and range.
#' Source values are extracted once per year, and each source geometry block
#' is sliced once before pairing it with the location blocks.
#' Only one location block's distance tables are retained. Its source
#' contributions are aggregated together and written directly to Parquet;
#' wide intermediate results are not retained in database views. Repeated
#' location identifiers are combined across the written blocks when necessary.
#' SQL execution uses at most eight partitions during this call, restoring the
#' previous setting on exit. Parquet reads preserve stored string types during
#' schema alignment; the reader setting is also restored on exit.
#' A batch is installed only after all its years and
#' schema alignment have completed successfully.
#'
#' Points, polygons, and multipolygons are supported. Neighbour selection uses
#' polygon centroids, as does [terra::nearby()] in the core function; weighting
#' distances are to the supplied geometry. Locations without contributing
#' sources receive zero. Every covariate, including non-air releases, receives
#' a five-digit decay-range suffix. This avoids the ambiguous unsuffixed
#' non-air columns currently returned by `calculate_tri()` for multiple ranges.
#'
#' Output datasets are directories named `tri_<first_year>_<last_year>.parquet`
#' containing one or more Parquet files. Existing batches, including single-file
#' outputs from earlier versions, are skipped before source processing.
#' All returned batches use the
#' union of their chemical/industry columns, with fields absent from a reporting
#' year filled with zero. Existing batches are rewritten only when their columns
#' need alignment; their source values and distances are not recalculated.
#' Use a new output directory when changing locations or calculation arguments.
#'
#' @return Invisibly, absolute Parquet paths, including skipped batches.
#'   Each batch contains `locs_id`, integer reporting `year`, and numeric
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
  C0 = NULL, # nolint: object_name_linter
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
    crs = .amadeusdb$list_crs$tri$crs,
    radius = radius
  )
  # ----------------------------------------------------------------------------
  # Check `years` and generate sequence.
  int_years <- amadeusdb:::sequence_years(year)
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
  # Limit wide aggregate overhead without changing other extractors' settings.
  chr_partitions <- sedonadb::sd_collect(sedonadb::sd_sql(paste0(
    "SELECT value FROM information_schema.df_settings WHERE name = ",
    "'datafusion.execution.target_partitions'"
  )))$value
  on.exit(
    sedonadb::sd_sql(paste0(
      "SET datafusion.execution.target_partitions = '",
      chr_partitions,
      "'"
    )),
    add = TRUE
  )
  sedonadb::sd_sql(paste0(
    "SET datafusion.execution.target_partitions = '",
    min(8L, as.integer(chr_partitions)),
    "'"
  ))
  # Keep rewritten Parquet string columns compatible with untouched blocks.
  chr_view_types <- sedonadb::sd_collect(sedonadb::sd_sql(paste0(
    "SELECT value FROM information_schema.df_settings WHERE name = ",
    "'datafusion.execution.parquet.schema_force_view_types'"
  )))$value
  on.exit(
    sedonadb::sd_sql(paste0(
      "SET datafusion.execution.parquet.schema_force_view_types = '",
      chr_view_types,
      "'"
    )),
    add = TRUE
  )
  sedonadb::sd_sql(
    "SET datafusion.execution.parquet.schema_force_view_types = 'false'"
  )
  # ----------------------------------------------------------------------------
  # Check outputs before reading CSV contents or registering database views.
  lgl_skip <- vapply(chr_parquet, amadeusdb::batch_skip, logical(1))
  if (all(lgl_skip)) {
    tri_align_batches(chr_parquet, locs_id)
    return(invisible(chr_parquet))
  }
  # ----------------------------------------------------------------------------
  # Identify which batches need execution.
  int_pending <- which(!lgl_skip)
  int_nbatch <- length(list_batch)
  # ----------------------------------------------------------------------------
  # Keep user identifiers separate from internal row indices.
  locs_id_sql <- amadeusdb::quote_sql(locs_id)
  chr_row <- make.unique(c(locs_id, "tri_locs_row"))[2]
  sf_register <- sf_locs[, locs_id, drop = FALSE]
  sf_register[[chr_row]] <- seq_len(nrow(sf_locs))
  lgl_duplicates <- anyDuplicated(sf_locs[[locs_id]]) > 0L
  # ----------------------------------------------------------------------------
  # Prepare invariant geometry, block indices, parameters, and SQL templates.
  vect_locations <- terra::vect(sf_locs)
  list_locs <- amadeusdb::batch_split(sf_register, 1000L)
  int_locs <- seq_along(list_locs)
  chr_locs_crs <- terra::crs(vect_locations)
  dbl_cutoffs <- if (use_threshold) 5 * decay_range else numeric(0)
  dbl_threshold <- if (use_threshold) max(dbl_cutoffs) else Inf
  list_geometry <- list(tri_prepare_geometry(
    vect_locations,
    list_locs,
    dbl_cutoffs
  ))
  chr_source_ranges <- paste0("in_range_", seq_along(decay_range))
  list_params <- c(list(as.integer(use_threshold)), as.list(decay_range))
  list_sql <- lapply(
    c(
      parts = "sedona_tri.sql",
      annual = "sedona_tri_year.sql",
      empty = "sedona_tri_empty.sql"
    ),
    read_sql
  )
  list_sql_args <- list(
    locs_id_sql = locs_id_sql,
    locs_row_sql = amadeusdb::quote_sql(chr_row)
  )
  # ----------------------------------------------------------------------------
  # Initiate database cleanup upon exit.
  chr_views <- character(0)
  chr_temporary <- character(0)
  on.exit(amadeusdb::cleanup_views(chr_views), add = TRUE)
  on.exit(unlink(chr_temporary, recursive = TRUE), add = TRUE)
  # ----------------------------------------------------------------------------
  # Register the extraction point data object in the SedonaDB session ! once !.
  amadeusdb::register_locs(sf_register)
  chr_views <- c(chr_views, "db_locs")
  # ----------------------------------------------------------------------------
  for (b in int_pending) {
    # --------------------------------------------------------------------------
    message("Processing batch ", b, "/", int_nbatch)
    # --------------------------------------------------------------------------
    # Stage complete location blocks without exposing an unfinished batch.
    int_yearsbatch <- df_years$time[list_batch[[b]]]
    chr_stage <- tempfile(pattern = ".tri_extract_", tmpdir = output)
    dir.create(chr_stage)
    chr_temporary <- c(chr_temporary, chr_stage)
    chr_annual <- file.path(chr_stage, paste0(int_yearsbatch, ".parquet"))
    for (i in seq_along(int_yearsbatch)) {
      # ------------------------------------------------------------------------
      # Import TRI data with core `amadeus` function.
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
      if (locs_id %in% chr_columns) {
        stop("`locs_id` must differ from TRI output columns.")
      }
      # ------------------------------------------------------------------------
      # Store each C0 vector once, separate from the shared distance table.
      df_source <- list_fields$source
      df_source$source_row <- seq_len(nrow(from))
      # ------------------------------------------------------------------------
      # Reuse prepared blocks; project only if a different source CRS is found.
      chr_source_crs <- terra::crs(from)
      int_crs <- match(
        TRUE,
        vapply(
          chr_locs_crs,
          terra::same.crs,
          logical(1),
          y = chr_source_crs
        )
      )
      if (is.na(int_crs)) {
        vect_locs <- terra::project(vect_locations, chr_source_crs)
        chr_locs_crs <- c(chr_locs_crs, chr_source_crs)
        int_crs <- length(chr_locs_crs)
        list_geometry[[int_crs]] <- tri_prepare_geometry(
          vect_locs,
          list_locs,
          dbl_cutoffs
        )
      }
      list_year_geometry <- list_geometry[[int_crs]]
      # ------------------------------------------------------------------------
      # Match source buffer eligibility once per year/range, across all fields.
      for (r in seq_along(decay_range)) {
        df_source[[chr_source_ranges[r]]] <- if (use_threshold) {
          terra::is.related(from, list_year_geometry$buffers[[r]], "intersects")
        } else {
          TRUE
        }
      }
      sedonadb::sd_to_view(
        sedonadb::as_sedonadb_dataframe(df_source),
        "db_tri",
        overwrite = TRUE
      )
      chr_views <- unique(c(chr_views, "db_tri"))
      list_sql_args$sql_sums <- list_fields$sql
      list_sql_args$year <- int_yearsbatch[i]
      list_sql_args$sql_columns <- tri_fill_columns(list_fields$columns_sql)
      sql_tri <- glue::glue_data(list_sql$parts, .x = list_sql_args)
      sql_empty <- glue::glue_data(list_sql$empty, .x = list_sql_args)
      list_sources <- amadeusdb::batch_split(df_source, 1000L)
      # Cache only source geometry; source values already live in db_tri.
      from <- from[, 0]
      list_source_geometry <- lapply(list_sources, function(s) from[s, ])
      dir.create(chr_annual[i])
      for (l in int_locs) {
        # Scope zero-filled output to this block, retaining original indices.
        sedonadb::sd_to_view(
          sedonadb::sd_sql(paste0(
            "SELECT * FROM db_locs WHERE ",
            list_sql_args$locs_row_sql,
            " BETWEEN ",
            min(list_locs[[l]]),
            " AND ",
            max(list_locs[[l]])
          )),
          "db_tri_locs",
          overwrite = TRUE
        )
        chr_views <- unique(c(chr_views, "db_tri_locs"))
        chr_parts <- character(0)
        for (s in seq_along(list_sources)) {
          # Each distance method is shared across every field and range.
          df_distance <- tri_distances(
            list_year_geometry$locs[[l]],
            list_source_geometry[[s]],
            list_locs[[l]],
            list_sources[[s]],
            dbl_threshold,
            neighbours = list_year_geometry$neighbours[[l]]
          )
          if (!nrow(df_distance)) {
            next
          }
          chr_part <- sprintf("db_tri_distance_%06d", s)
          sedonadb::sd_to_view(
            sedonadb::as_sedonadb_dataframe(df_distance),
            chr_part
          )
          chr_views <- c(chr_views, chr_part)
          chr_parts <- c(chr_parts, chr_part)
        }
        # ----------------------------------------------------------------------
        # Aggregate all source blocks once, streaming the wide result to disk.
        if (length(chr_parts)) {
          sedonadb::sd_to_view(
            sedonadb::sd_sql(paste(
              paste0("SELECT * FROM ", chr_parts),
              collapse = " UNION ALL "
            )),
            "db_tri_distance"
          )
          chr_views <- c(chr_views, "db_tri_distance")
        }
        sedonadb::sd_write_parquet(
          sedonadb::sd_sql(
            if (length(chr_parts)) sql_tri else sql_empty,
            params = if (length(chr_parts)) {
              list_params
            } else {
              list(int_yearsbatch[i])
            }
          ),
          file.path(chr_annual[i], sprintf("part_%06d.parquet", l)),
          single_file_output = TRUE
        )
        chr_views <- amadeusdb::batch_drop(
          chr_views,
          c(if (length(chr_parts)) "db_tri_distance", chr_parts, "db_tri_locs")
        )
      }
      # ------------------------------------------------------------------------
      # Only repeated identifiers require combining the written block totals.
      if (lgl_duplicates && length(list_locs) > 1L) {
        chr_views <- amadeusdb::batch_read(
          chr_annual[i],
          "db_tri_year",
          chr_views
        )
        sql_columns <- list_fields$columns_sql
        list_sql_args$sql_totals <- paste0(
          "COALESCE(SUM(p.",
          sql_columns,
          "), 0.0) AS ",
          sql_columns,
          collapse = ", "
        )
        list_sql_args$sql_parts <- "SELECT * FROM db_tri_year"
        sql_year <- glue::glue_data(list_sql$annual, .x = list_sql_args)
        chr_combined <- file.path(
          chr_stage,
          paste0(int_yearsbatch[i], "_combined.parquet")
        )
        sedonadb::sd_write_parquet(
          sedonadb::sd_sql(sql_year, params = list(int_yearsbatch[i])),
          paste0(chr_combined, "/"),
          single_file_output = FALSE
        )
        chr_views <- amadeusdb::batch_drop(chr_views, "db_tri_year")
        unlink(chr_annual[i], recursive = TRUE)
        chr_annual[i] <- chr_combined
      }
      chr_views <- amadeusdb::batch_drop(chr_views, "db_tri")
    }
    # --------------------------------------------------------------------------
    # Align schemas on disk, then install the completed batch by renaming files.
    tri_align_batches(chr_annual, locs_id)
    chr_files <- unlist(
      lapply(
        chr_annual,
        list.files,
        pattern = "\\.parquet$",
        full.names = TRUE,
        recursive = TRUE
      ),
      use.names = FALSE
    )
    chr_ready <- file.path(chr_stage, "batch")
    dir.create(chr_ready)
    if (
      !all(file.rename(
        chr_files,
        file.path(
          chr_ready,
          sprintf("part_%06d.parquet", seq_along(chr_files))
        )
      ))
    ) {
      stop("Could not assemble TRI batch: ", chr_parquet[b])
    }
    if (!file.rename(chr_ready, chr_parquet[b])) {
      stop("Could not install TRI batch: ", chr_parquet[b])
    }
    # --------------------------------------------------------------------------
    unlink(chr_stage, recursive = TRUE)
  }
  # ----------------------------------------------------------------------------
  # Align all returned batches, including outputs from an earlier run.
  tri_align_batches(chr_parquet, locs_id)
  # ----------------------------------------------------------------------------
  # Return parquet file out paths.
  invisible(chr_parquet)
}

################################################################################
#' Align the schemas of annual TRI Parquet batches
#'
#' @description
#' Give all supplied TRI batches the same columns by filling absent covariates
#' with zero and arranging columns consistently. Reuse existing covariate values
#' without processing source files or recalculating distances.
#'
#' @param paths character. Parquet file or dataset directory paths from
#'   [sedona_tri()], including batches skipped during a resumed run.
#' @param locs_id character(1). Unquoted location identifier column name.
#'
#' @details
#' Read each schema separately, then form the union of covariate names in
#' first-appearance order. The common schema starts with `locs_id` and `year`.
#' Existing columns retain their values and types; missing covariates are added
#' as SQL `DOUBLE` zeros. Existing missing values are not replaced. The caller
#' must supply compatible key and covariate types; this helper aligns column
#' names and order, not conflicting types or calculation arguments.
#'
#' Batches already matching the common schema are left unchanged. Each changed
#' batch is written to a temporary dataset beside the original. After writing
#' succeeds, the original is moved aside before installing the replacement.
#' If installation fails, the original is restored; if restoration also fails,
#' the original is retained at the backup path reported in the error.
#' Replacements occur one batch at a time; a later failure does not roll back
#' earlier successful replacements. Temporary datasets and registered views are
#' cleaned on exit. Rewritten single-file batches become dataset directories.
#' After rewriting, SedonaDB's file-list cache is cleared so subsequent reads
#' see the replacement part files. Its configured size is restored immediately.
#'
#' Each batch is registered once, and that view serves both schema inspection
#' and any rewrite. Only column names are collected into R; covariate rows
#' remain in SedonaDB. Uses the default context and reserves view names
#' prefixed with `db_tri_batch_`.
#' Fewer than two paths are returned immediately without reading any batches.
#'
#' @return Invisibly, the supplied character vector of Parquet paths. Batches
#'   may have been replaced to align their schemas.
#' @seealso [sedona_tri()], [batch_read()], [view_schema()], [batch_write()]
#' @keywords internal
tri_align_batches <- function(
  paths,
  locs_id
) {
  if (length(paths) < 2L) {
    return(invisible(paths))
  }
  # ----------------------------------------------------------------------------
  # Inspect batches separately because their schemas may not yet be compatible.
  chr_views <- character(0)
  chr_temporary <- character(0)
  on.exit(amadeusdb::cleanup_views(chr_views), add = TRUE)
  on.exit(unlink(chr_temporary, recursive = TRUE), add = TRUE)
  int_paths <- seq_along(paths)
  chr_batches <- sprintf("db_tri_batch_%06d", int_paths)
  list_columns <- vector("list", length(paths))
  for (i in int_paths) {
    chr_views <- amadeusdb::batch_read(paths[i], chr_batches[i], chr_views)
    list_columns[[i]] <- amadeusdb::view_schema(chr_batches[i])
  }
  chr_columns <- setdiff(
    unique(unlist(list_columns, use.names = FALSE)),
    c(locs_id, "year")
  )
  chr_schema <- c(locs_id, "year", chr_columns)
  locs_id_sql <- amadeusdb::quote_sql(locs_id)
  sql_columns <- amadeusdb::quote_sql(chr_columns)
  # ----------------------------------------------------------------------------
  # Replaced datasets must not retain cached listings of their old part files.
  if (any(!vapply(list_columns, identical, logical(1), chr_schema))) {
    on.exit(
      {
        chr_cache <- sedonadb::sd_collect(sedonadb::sd_sql(paste0(
          "SELECT value FROM information_schema.df_settings WHERE name = ",
          "'datafusion.runtime.list_files_cache_limit'"
        )))$value
        sedonadb::sd_sql("SET datafusion.runtime.list_files_cache_limit = '0'")
        sedonadb::sd_sql(paste0(
          "SET datafusion.runtime.list_files_cache_limit = '",
          chr_cache,
          "'"
        ))
      },
      add = TRUE
    )
  }
  # ----------------------------------------------------------------------------
  # Write replacements beside their originals and replace only after success.
  for (i in int_paths) {
    if (identical(list_columns[[i]], chr_schema)) {
      chr_views <- amadeusdb::batch_drop(chr_views, chr_batches[i])
      next
    }
    sql_select <- tri_fill_columns(
      sql_columns,
      sql_columns[chr_columns %in% list_columns[[i]]]
    )
    chr_path <- tempfile(
      pattern = ".tri_schema_",
      tmpdir = dirname(paths[i]),
      fileext = ".parquet"
    )
    chr_temporary <- c(chr_temporary, chr_path)
    amadeusdb::batch_write(
      locs_id = locs_id_sql,
      time_id = "year",
      columns = sql_select,
      views = chr_batches[i],
      parquet = paste0(chr_path, "/"),
      single = FALSE
    )
    chr_views <- amadeusdb::batch_drop(chr_views, chr_batches[i])
    chr_backup <- tempfile(
      pattern = ".tri_schema_backup_",
      tmpdir = dirname(paths[i]),
      fileext = ".parquet"
    )
    if (!file.rename(paths[i], chr_backup)) {
      stop("Could not replace TRI batch after schema alignment: ", paths[i])
    }
    if (!file.rename(chr_path, paths[i])) {
      if (!file.rename(chr_backup, paths[i])) {
        stop("Could not restore TRI batch; original retained at: ", chr_backup)
      }
      stop("Could not replace TRI batch after schema alignment: ", paths[i])
    }
    unlink(chr_backup, recursive = TRUE)
  }
  invisible(paths)
}

################################################################################
#' Build a TRI column selection with zeros for absent fields
#'
#' @description
#' Select available covariates and substitute SQL `DOUBLE` zeros for absent
#' covariates, preserving the requested column order.
#'
#' @param columns character. Target SQL column identifiers, already quoted by
#'   [quote_sql()]. Callers can prepare this vector once for a common schema.
#' @param available character. Already-quoted identifiers available in the
#'   source view. Defaults to an empty vector to generate zeros for all targets.
#'
#' @return Character(1) containing comma-separated SQL selection expressions.
#'   Existing columns are selected unchanged; absent columns receive zero with
#'   the corresponding target alias. No query is executed or input validated.
#' @seealso [sedona_tri()], [tri_align_batches()], [quote_sql()]
#' @keywords internal
tri_fill_columns <- function(
  columns,
  available = character(0)
) {
  lgl_missing <- !columns %in% available
  columns[lgl_missing] <- paste0("CAST(0 AS DOUBLE) AS ", columns[lgl_missing])
  paste(columns, collapse = ", ")
}

################################################################################
#' Resolve TRI source fields and construct exponential-decay SQL aggregates
#'
#' @description
#' Map target fields to source-value columns using the conventions of
#' [amadeus::calculate_tri()], name each field/range combination, and build the
#' SQL expressions used by [sedona_tri()].
#'
#' @param from SpatVector. One reporting year's TRI sources from
#'   [amadeus::process_tri()]. Selected source-value columns must be numeric.
#' @param C0 NULL or character. NULL uses each target field's own values and
#'   warns when there is only one target. A single column name supplies every
#'   target; otherwise supply one column name per target, in target-field order.
#' @param decay_range numeric. Positive whole decay ranges in metres, already
#'   validated, deduplicated, and ordered by [sedona_tri()].
#'
#' @details
#' Target names come from the `tri_target_fields` attribute of `from`. If that
#' attribute is absent or empty, all columns except `YEAR`, `LONGITUDE`, and
#' `LATITUDE` are treated as targets. Empty targets, invalid source selections,
#' nonnumeric source values, and duplicate output names raise errors.
#'
#' Selected source values are extracted once. Repeated `C0` selections share
#' one source column. SQL refers to weighting distances as `d.distance`,
#' neighbour distances as `d.neighbour_distance`, and source values
#' as `s.c0_1`, `s.c0_2`, and so on, in first-appearance order among unique
#' source-value fields. The caller supplies SQL parameter
#' `$1` for the threshold flag and `$2` onward for the decay ranges in their
#' supplied order. Each expression sums `C0 * exp(-3 * distance / decay_range)`;
#' thresholding includes neighbour distances equal to five times the range and
#' checks the source buffer eligibility flags `s.in_range_1`, `s.in_range_2`,
#' and so on.
#' SQL ignores
#' missing source values and returns zero when no values contribute.
#'
#' This helper prepares source values and SQL text. It does not register views,
#' calculate distances, or execute the aggregates.
#'
#' @return A named list with five components:
#' \describe{
#'   \item{c0}{Character vector of source-value column names, one per target.
#'     A scalar `C0` is repeated to match the targets.}
#'   \item{columns}{Character vector of output names formatted as
#'     `sprintf("%s_%05d", target_field, decay_range)`, with targets varying
#'     fastest within each range.}
#'   \item{columns_sql}{The same output names, already quoted for SQL reuse.}
#'   \item{source}{Data frame containing each distinct selected source-value
#'     column once, named `c0_1`, `c0_2`, and so on to match the SQL.}
#'   \item{sql}{Character(1) containing comma-separated SQL aggregates with
#'     quoted output aliases, in the same order as `columns`.}
#' }
#' @seealso [sedona_tri()], [tri_distances()], [amadeus::calculate_tri()]
#' @keywords internal
tri_fields <- function(
  from,
  C0, # nolint: object_name_linter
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
  chr_unique <- unique(chr_c0)
  df_values <- as.data.frame(from)[, chr_unique, drop = FALSE]
  if (!all(vapply(df_values, is.numeric, logical(1)))) {
    stop("TRI source-value columns selected by `C0` must be numeric.")
  }
  names(df_values) <- paste0("c0_", seq_along(chr_unique))
  int_c0 <- match(chr_c0, chr_unique)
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
  sql_columns <- amadeusdb::quote_sql(chr_columns)
  chr_parameter <- paste0("CAST($", df_terms$range + 1L, " AS DOUBLE)")
  chr_sql <- paste0(
    "COALESCE(SUM(CASE WHEN NOT CAST($1 AS BOOLEAN) OR (s.in_range_",
    df_terms$range,
    " AND d.neighbour_distance <= 5 * ",
    chr_parameter,
    ") THEN s.c0_",
    int_c0[df_terms$field],
    " * EXP(-3.0 * d.distance / ",
    chr_parameter,
    ") ELSE 0.0 END), 0.0) AS ",
    sql_columns
  )
  list(
    c0 = chr_c0,
    columns = chr_columns,
    columns_sql = sql_columns,
    source = df_values,
    sql = paste(chr_sql, collapse = ",\n")
  )
}

################################################################################
#' Cache TRI location geometry and source-selection buffers
#'
#' @description
#' Prepare location blocks, polygon centroid blocks for neighbour selection,
#' and buffers covering all locations for each requested source cutoff.
#'
#' @param locs SpatVector. Locations already prepared in the source CRS.
#' @param blocks list. Location row-index blocks from [batch_split()].
#' @param thresholds numeric. Buffer distances, five times the decay ranges.
#'   An empty vector disables buffering and centroid preparation.
#'
#' @return A list containing `locs` (weighting geometry blocks), `neighbours`
#'   (centroid blocks for polygons, original blocks for points), and `buffers`
#'   (one full-location buffer vector per threshold, using `quadsegs = 90`).
#' @details
#' The caller caches this result once per source CRS across all reporting years.
#' Buffers include all locations, so source eligibility does not depend on block
#' size. Polygon centroids match the default selection geometry in
#' [terra::nearby()]; weights still use distances to the original geometry.
#' @seealso [sedona_tri()], [tri_distances()]
#' @keywords internal
tri_prepare_geometry <- function(
  locs,
  blocks,
  thresholds
) {
  list_locs <- lapply(blocks, function(rows) locs[rows, ])
  list_neighbours <- list_locs
  if (length(thresholds) && terra::geomtype(locs) == "polygons") {
    vect_centroids <- terra::centroids(locs)
    list_neighbours <- lapply(blocks, function(rows) vect_centroids[rows, ])
  }
  list(
    locs = list_locs,
    neighbours = list_neighbours,
    buffers = lapply(thresholds, function(threshold) {
      terra::buffer(locs, width = threshold, quadsegs = 90)
    })
  )
}

################################################################################
#' Calculate one block of TRI location-to-source distances
#'
#' @description
#' Measure neighbour and weighting distances once per supplied block with
#' [terra::distance()], retain finite pairs within the inclusive neighbour
#' cutoff, and attach the corresponding full-table row indices.
#'
#' @param locs SpatVector. A nonempty block of extraction geometries, already
#'   transformed to the CRS of `from`.
#' @param from SpatVector. A nonempty block of TRI source points.
#' @param loc_rows integer. Full location-table row indices corresponding to
#'   the rows of `locs`, in the same order and of length `nrow(locs)`.
#' @param source_rows integer. Full source-table row indices corresponding to
#'   the rows of `from`, in the same order and of length `nrow(from)`.
#' @param threshold numeric(1). Inclusive maximum distance in metres. Use `Inf`
#'   to retain all finite distances. [sedona_tri()] supplies five times the
#'   largest decay range when thresholding is enabled.
#' @param neighbours SpatVector. Neighbour-selection geometry in the same row
#'   order and CRS as `locs`. Supply polygon centroids from
#'   [tri_prepare_geometry()]; for points this defaults to `locs`.
#'
#' @details
#' Locations vary fastest within each source, matching the column-major order
#' of the distance matrix. Each retained row identifies one pair; repeated
#' location identifiers are not aggregated here. Nonfinite distances and pairs
#' beyond `threshold` are discarded. A block with no retained pairs returns
#' a zero-row data frame with the same four columns.
#'
#' The caller limits block dimensions, checks the row-index correspondence,
#' and prepares compatible coordinate systems. This helper does not split
#' inputs or transform geometries. [sedona_tri()] uses blocks of at most
#' 1,000 locations by 1,000 sources. Neighbour distances use `method = "geo"`;
#' weights use `method = "haversine"` on the original location geometry. Each
#' is reused for every target field and range. With an infinite threshold, the
#' neighbour calculation is skipped and its unused column reuses weighting
#' distances.
#' SQL applies each range's neighbour cutoff and source buffer eligibility.
#'
#' @return A data frame with `loc_row` and `source_row` containing the supplied
#'   full-table indices, plus numeric `distance` (weights) and
#'   `neighbour_distance` (selection) in metres.
#' @seealso [sedona_tri()], [tri_fields()], [terra::distance()]
#' @keywords internal
tri_distances <- function(
  locs,
  from,
  loc_rows,
  source_rows,
  threshold,
  neighbours = locs
) {
  dbl_distance <- as.vector(terra::distance(locs, from, method = "haversine"))
  dbl_neighbour <- if (is.finite(threshold)) {
    as.vector(terra::distance(neighbours, from, method = "geo"))
  } else {
    dbl_distance
  }
  int_keep <- which(
    is.finite(dbl_distance) &
      is.finite(dbl_neighbour) &
      dbl_neighbour <= threshold
  )
  data.frame(
    loc_row = loc_rows[(int_keep - 1L) %% length(loc_rows) + 1L],
    source_row = source_rows[(int_keep - 1L) %/% length(loc_rows) + 1L],
    distance = dbl_distance[int_keep],
    neighbour_distance = dbl_neighbour[int_keep]
  )
}
