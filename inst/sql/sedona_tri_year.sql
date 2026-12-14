-- Combine block totals and retain locations without contributing sources.
SELECT
  l.{locs_id_sql},
  CAST($1 AS INTEGER) AS year,
  {sql_totals}
FROM (SELECT DISTINCT {locs_id_sql} FROM db_locs) l
LEFT JOIN ({sql_parts}) p
  ON l.{locs_id_sql} IS NOT DISTINCT FROM p.{locs_id_sql}
GROUP BY l.{locs_id_sql}
