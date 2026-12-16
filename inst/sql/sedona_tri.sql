-- Each distance method is measured once per location/source block in R.
-- Geo neighbour distances and source buffer flags determine eligibility.
-- Haversine distances determine weights; reuse both across fields and ranges.
SELECT
  l.{locs_id_sql} AS {locs_id_sql},
  CAST({year} AS INTEGER) AS year,
  {sql_sums}
FROM db_tri_locs l
LEFT JOIN db_tri_distance d ON l.{locs_row_sql} = d.loc_row
LEFT JOIN db_tri s ON s.source_row = d.source_row
GROUP BY l.{locs_id_sql}
