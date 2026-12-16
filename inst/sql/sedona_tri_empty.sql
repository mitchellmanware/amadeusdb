-- Supply zero covariates when this location block has no contributing sources.
SELECT DISTINCT
  {locs_id_sql},
  CAST($1 AS INTEGER) AS year,
  {sql_columns}
FROM db_tri_locs
