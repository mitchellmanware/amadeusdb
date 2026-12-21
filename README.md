# amadeusdb <a><img src="man/figures/amadeusdb.svg" align="right" width="250" alt="amadeusdb logo" /></a>

[![Project Status: WIP – Initial development is in progress, but there has not yet been a stable, usable release suitable for the public.](https://www.repostatus.org/badges/latest/wip.svg)](https://www.repostatus.org/#wip)
[![Package version](https://img.shields.io/badge/dynamic/regex?url=https%3A%2F%2Fraw.githubusercontent.com%2Fmitchellmanware%2Famadeusdb%2FHEAD%2FDESCRIPTION&search=Version%3A%5Cs%2B%28%5CS%2B%29&replace=%241&label=version&color=blue)](https://github.com/mitchellmanware/amadeusdb)
[![R-CMD-check](https://github.com/mitchellmanware/amadeusdb/actions/workflows/check-standard.yaml/badge.svg)](https://github.com/mitchellmanware/amadeusdb/actions/workflows/check-standard.yaml)
[![lint](https://github.com/mitchellmanware/amadeusdb/actions/workflows/lint.yaml/badge.svg)](https://github.com/mitchellmanware/amadeusdb/actions/workflows/lint.yaml)
[![cov](https://mitchellmanware.github.io/amadeusdb/badges/coverage.svg)](https://github.com/mitchellmanware/amadeusdb/actions)

`amadeusdb` extends [amadeus](https://niehs.github.io/amadeus/) with a
`sedonadb` backend for processing environmental data, extracting covariates,
and joining results. Outputs are written to Parquet. The package is under
development, and its API may change.

## Tier 2a: Process and Calculate Covariates

The `sedona_*` functions process local environmental data downloaded with
`amadeus` and calculate covariates for specified locations and dates or years
using `sedonadb`:

- `sedona_geos()` extracts NASA GEOS-CF raster values at points or summarizes
  them within polygons. Results include the selected vertical `level`.
- `sedona_hms()` calculates daily NOAA HMS light, medium, and heavy smoke
  indicators.
- `sedona_merra2()` extracts 2D NASA MERRA-2 variables at each available time
  slice, preserving native UTC timestamps. Supply complete daily files from
  one collection with the same time schedule and band ordering. Variables
  with a vertical dimension are not supported.
- `sedona_tri()` calculates annual EPA TRI covariates using exponential decay
  of source values with distance. Supply reporting years through `year` and
  decay ranges in metres through `decay_range`.

Locations are transformed and optionally buffered. Each function writes
results in batches and returns a character vector of absolute Parquet paths.
GEOS-CF, HMS, and MERRA-2 write files; TRI writes dataset directories
named `tri_<first_year>_<last_year>.parquet`, each containing one or more
Parquet files. The integer `batch` argument counts source files for GEOS-CF,
HMS, and MERRA-2, and reporting years for TRI.

Existing extraction batches are skipped and included in the returned paths.
Their contents are not checked against the supplied locations or calculation
settings, so use a new output directory when these change. TRI aligns columns
across returned batches, filling fields absent from a reporting year with zero;
this can rewrite existing batches without recalculating their source values.

### Tier 2a.1: Join Variables

`join_variables()` combines separate variable tables from one data source
into a wider Parquet dataset using shared location and time keys. Full outer
joins retain all keys present in any input table, leaving unmatched values
missing. Timestamp keys must match exactly. Keys must be non-missing and
unique within each input group, and non-key column names must be distinct
across groups. For GEOS-CF outputs, include `"level"` in `by`, for example
`c("site_id", "time", "level")`.

Supply a list of vectors of file paths, with one element per variable and all
of that variable's batch files in the same element. Use a separate output
directory for the joined dataset.

## Tier 3a: Join Covariates

`join_covariates()` combines covariates from multiple data sources with an
observation table using left joins.
Hourly covariates match by location and calendar hour, daily covariates by
location and date, annual covariates by location and calendar year, and static
covariates by location alone. Supply annual tables through `annual`, with a
`year` column (or set `year_id` to its name). For example, pass paths returned
by `sedona_tri()` as `annual = list(tri = tri_paths)`. Covariate inputs accept
Parquet files or dataset directories, including the directories returned by
TRI. Temporal keys must already represent UTC. Right-hand keys must be
non-missing and unique after temporal normalization; for GEOS-CF, supply a
single level per location and hour. The combined dataset is written to
Parquet, omitting rows with missing values by default. Set `na_omit = FALSE`
to preserve every observation row, with unmatched covariates left missing.

## Example

Run this example from the `amadeusdb` repository root, with the package and
its dependencies installed or loaded for development. The relative paths
refer to fixtures in `tests/testdata`; no downloads are needed. Raster
extraction requires GDAL to be available to SedonaDB. If it is not already
loaded, set `AMADEUSDB_GDAL_LIBRARY` to the GDAL shared library path and run
`dyn.load(Sys.getenv("AMADEUSDB_GDAL_LIBRARY"), local = FALSE, now = TRUE)`.

The example calculates hourly GEOS-CF and daily HMS covariates for four county
polygons, joins the GEOS-CF variables, and combines the results with a fixture
observation table containing a simulated outcome. Fresh output directories
keep each run separate. Function messages have been omitted below.

```r
# ------------------------------------------------------------------------------
# Fresh directories for extraction and joined results.
chr_tempdir <- tempfile("amadeusdb_example_")
chr_hmsdir <- file.path(chr_tempdir, "hms")
chr_geosdir <- file.path(chr_tempdir, "geos")
chr_geosjoin <- file.path(chr_tempdir, "geos_joined")
chr_joined <- file.path(chr_tempdir, "joined")

# ------------------------------------------------------------------------------
# Date of interest.
chr_dates <- "2018-01-01"

# ------------------------------------------------------------------------------
# Import fixture county polygons.
polygons <- sf::st_read(
  file.path("tests", "testdata", "locs", "polygons.shp"),
  quiet = TRUE
)

# ------------------------------------------------------------------------------
# Define GEOS-CF collection directories and variables.
df_geos_input <- data.frame(
  asset = c("aqc_tavg", "chm_tavg"),
  variable = c("O3", "CO")
)

# ------------------------------------------------------------------------------
# Split the data.frame into a list.
list_geos_input <- split(df_geos_input, seq_len(nrow(df_geos_input)))

# ------------------------------------------------------------------------------
# Covariates with `sedona_geos` (all variables in the list).
list_geos_sptmpl <- lapply(
  list_geos_input,
  function(x) {
    amadeusdb::sedona_geos(
      date = chr_dates,
      input = file.path("tests", "testdata", "geos", x$asset),
      output = chr_geosdir,
      variable = x$variable,
      locs = polygons,
      locs_id = "NAME",
      radius = 0L
    )
  }
)

# ------------------------------------------------------------------------------
# Join GEOS-CF variables, retaining their shared vertical level as a key.
db_geos <- amadeusdb::join_variables(
  input = list_geos_sptmpl,
  output = chr_geosjoin,
  by = c("NAME", "time", "level")
)

# ------------------------------------------------------------------------------
# Covariates with `sedona_hms`.
db_hms <- amadeusdb::sedona_hms(
  date = chr_dates,
  input = file.path("tests", "testdata", "hms"),
  output = chr_hmsdir,
  locs = polygons,
  locs_id = "NAME",
  radius = 0
)

# ------------------------------------------------------------------------------
# Join GEOS-CF and HMS covariates to the fixture observations.
db_join <- amadeusdb::join_covariates(
  input = file.path("tests", "testdata", "locs", "db_hourly.parquet"),
  output = chr_joined,
  hourly = list(geos = db_geos),
  daily = list(hms = db_hms),
  static = NULL,
  locs_id = "NAME",
  prefix = FALSE
)

# ------------------------------------------------------------------------------
# Collect these small results into R and sort them for display.
df_join <- sedonadb::sd_collect(sedonadb::sd_read_parquet(db_join))
df_join <- df_join[order(df_join$NAME, df_join$time), ]
rownames(df_join) <- NULL
print(df_join)
```

```
      NAME                time       lon      lat   outcome level         o3_0         co_0
1 Alamance 2018-01-01 00:30:00 -79.39793 36.03757 0.3436570    72 3.075305e-08 1.661477e-07
2 Alamance 2018-01-01 01:30:00 -79.39793 36.03757 0.8346653    72 2.935121e-08 1.727326e-07
3  Chatham 2018-01-01 00:30:00 -79.25672 35.69645 0.3777033    72 3.147579e-08 1.572225e-07
4  Chatham 2018-01-01 01:30:00 -79.25672 35.69645 0.9145516    72 3.037470e-08 1.633805e-07
5   Durham 2018-01-01 00:30:00 -78.87809 36.02862 0.1266433    72 2.936091e-08 1.691745e-07
6   Durham 2018-01-01 01:30:00 -78.87809 36.02862 0.1558236    72 2.887100e-08 1.730430e-07
7   Orange 2018-01-01 00:30:00 -79.12178 36.05355 0.8884222    72 2.979747e-08 1.664581e-07
8   Orange 2018-01-01 01:30:00 -79.12178 36.05355 0.1655643    72 2.874003e-08 1.716072e-07
  light_00000 medium_00000 heavy_00000
1           0            0           0
2           0            0           0
3           0            0           0
4           0            0           0
5           0            0           0
6           0            0           0
7           0            0           0
8           0            0           0
```

## Data Sources

The table below lists `amadeus`-downloadable data sources and their associated `amadeusdb` Tier 2 function(s).

| Data Source | `amadeusdb` |
| :--- | :--- |
| NASA Goddard Earth Observing System Composition Forecasting (GEOS-CF) | `sedona_geos()` |
| NOAA Hazard Mapping System Fire and Smoke Product | `sedona_hms()` |
| NASA MERRA-2 | `sedona_merra2()` (2D variables) |
| EPA Toxics Release Inventory (TRI) | `sedona_tri()` |
| Climatology Lab gridMET | Not yet supported |
| Climatology Lab TerraClimate | Not yet supported |
| Drought indices and classifications (SPEI, EDDI, USDM) | Not yet supported |
| Emissions Database for Global Atmospheric Research (EDGAR) | Not yet supported |
| EPA Air Quality System (AQS) | Not yet supported |
| EPA Ecoregions | Not yet supported |
| EPA National Emissions Inventory (NEI) | Not yet supported |
| IMPROVE aerosol monitoring | Not yet supported |
| Köppen-Geiger climate classification | Not yet supported |
| NASA Black Marble (VIIRS nighttime lights) | Not yet supported |
| NASA MODIS (including MCD14ML fire detections) | Not yet supported |
| NASA SEDAC Global Roads Open Access Data Set (gROADS) | Not yet supported |
| NASA SEDAC population density | Not yet supported |
| National Land Cover Database (NLCD) | Not yet supported |
| NOAA GOES Aerosol Detection Product (ADP) | Not yet supported |
| NOAA North American Regional Reanalysis (NARR) | Not yet supported |
| PRISM climate data | Not yet supported |
| USDA CropScape Cropland Data Layer (CDL) | Not yet supported |
| USGS Global Multi-resolution Terrain Elevation Data (GMTED2010) | Not yet supported |
| USGS Hydrologic Unit Codes (HUC) | Not yet supported |
