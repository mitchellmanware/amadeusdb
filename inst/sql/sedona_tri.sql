-- Distances are measured once per location/source pair in the source CRS.
-- Reuse them for every C0 field and decay range, applying each cutoff here.
SELECT
  l.{locs_id_sql} AS {locs_id_sql},
  {sql_sums}
FROM db_tri_distance d
JOIN db_locs l ON l.{locs_row_sql} = d.loc_row
JOIN db_tri s ON s.source_row = d.source_row
GROUP BY l.{locs_id_sql}
