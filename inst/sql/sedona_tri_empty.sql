-- Supply zero covariates when every location/source block is empty.
SELECT DISTINCT
  {locs_id_sql},
  CAST($1 AS INTEGER) AS year,
  {sql_columns}
FROM db_locs
