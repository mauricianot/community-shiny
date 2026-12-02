
sql_no_landcover <- function(route_wkt) {
  sprintf("
    WITH
    input_line AS (
        SELECT ST_GeomFromText('%s', 4326) AS geom 
    ),
    line_properties AS (
        SELECT
        geom,
        ST_Length(geom::geography) AS total_length_meters, 
        CEIL(ST_Length(geom::geography) / 100.0) AS num_segments  
        FROM
        input_line
    )
    SELECT
    ST_LineSubstring(
        lp.geom,
        (n * 100.0) / lp.total_length_meters,
        LEAST(((n + 1) * 100.0) / lp.total_length_meters, 1.0)
    )::geometry AS segment_geom,
    ROW_NUMBER() OVER ( ORDER BY n) AS segment_order
    FROM
        line_properties lp,
        generate_series( 0, CAST(lp.num_segments -1 AS int) ) AS n
    WHERE
    (n * 100.0) / lp.total_length_meters < 1.0
    ORDER BY
    segment_order;"  , route_wkt)
}


---- ======== with intersection by landcover WITH
--Approach 1 (ST_Difference): Gives you the precise parts of the 100m segments that are outside any polygon, along with NULL for gridvalue as there's no associated landcover.
--Approach 2 (NOT EXISTS): Gives you only the full 100m segments that are entirely outside all polygons, meaning gridvalue wouldn't be applicable here either.

  input_line AS (
    SELECT
      ST_SetSRID(
        ST_GeomFromText(
          'LINESTRING(48.535135 -20.568356, 48.535108 -20.569664, 48.534806 -20.571542, 48.534472 -20.574512, 48.5335 -20.577701)'
        ),
        4326
      ) AS geom
  ),
  line_properties AS (
    SELECT
      geom,
      ST_Length(geom::geography) AS total_length_meters,
      CEIL(ST_Length(geom::geography) / 100.0) AS num_segments
    FROM
      input_line
  ),
  segmented_lines AS (
    SELECT
      ST_LineSubstring(
        lp.geom,
        (n * 100.0) / lp.total_length_meters,
        LEAST(((n + 1) * 100.0) / lp.total_length_meters, 1.0)
      ) AS segment_geom,
      ROW_NUMBER() OVER (
        ORDER BY
          n
      ) AS segment_order
    FROM
      line_properties lp,
      generate_series(
        0,
        CAST(lp.num_segments - 1 AS int)
      ) AS n
    WHERE
      (n * 100.0) / lp.total_length_meters < 1.0
  )
SELECT
  sl.segment_order,
  lc.id AS landcover_id,
  lc.nature AS landcover_nature,
  lc.gridvalue,
  -- Get the intersection of the line segment and the landcover polygon
  ST_Intersection(sl.segment_geom, lc.geom) AS intersected_geom,
  -- Calculate the length of the intersected segment (optional, but often useful)
  ST_Length(ST_Intersection(sl.segment_geom, lc.geom)::geography) AS intersected_length_meters
FROM
  segmented_lines sl
  INNER JOIN sol.landcover lc ON ST_Intersects(sl.segment_geom, lc.geom)
WHERE
  -- Ensure the intersection actually results in a line (not a point or empty geometry)
  ST_GeometryType(ST_Intersection(sl.segment_geom, lc.geom)) LIKE 'ST_Line%';


---This approach is best if a single 100m segment 
-- might partially intersect a polygon and partially not. You want the part that's "outside".

  WITH
  input_line AS (
    SELECT
      ST_SetSRID(
        ST_GeomFromText(
          'LINESTRING(48.535135 -20.568356, 48.535108 -20.569664, 48.534806 -20.571542, 48.534472 -20.574512, 48.5335 -20.577701)'
        ),
        4326
      ) AS geom
  ),
  line_properties AS (
    SELECT
      geom,
      ST_Length(geom::geography) AS total_length_meters,
      CEIL(ST_Length(geom::geography) / 100.0) AS num_segments
    FROM
      input_line
  ),
  segmented_lines AS (
    SELECT
      ST_LineSubstring(
        lp.geom,
        (n * 100.0) / lp.total_length_meters,
        LEAST(((n + 1) * 100.0) / lp.total_length_meters, 1.0)
      ) AS segment_geom,
      ROW_NUMBER() OVER (
        ORDER BY
          n
      ) AS segment_order
    FROM
      line_properties lp,
      generate_series(
        0,
        CAST(lp.num_segments - 1 AS int)
      ) AS n
    WHERE
      (n * 100.0) / lp.total_length_meters < 1.0
  ),
  -- Aggregate all landcover polygons into a single multipolygon for efficient differencing
  all_landcover_union AS (
    SELECT
      ST_Union(geom) AS union_geom
    FROM
      sol.landcover
  )
SELECT
  sl.segment_order,
  -- Calculate the difference between the line segment and the union of all landcover polygons
  -- This gives the portion of the line that is OUTSIDE any landcover
  ST_Difference(sl.segment_geom, COALESCE(alu.union_geom, ST_GeomFromText('POLYGON EMPTY', 4326))) AS non_intersecting_geom,
  -- Length of the non-intersecting part
  ST_Length(ST_Difference(sl.segment_geom, COALESCE(alu.union_geom, ST_GeomFromText('POLYGON EMPTY', 4326)))::geography) AS non_intersecting_length_meters
FROM
  segmented_lines sl
  LEFT JOIN all_landcover_union alu ON TRUE -- Join is always true, but ST_Difference handles non-intersection
WHERE
  -- Ensure the result is a line (not a point or empty geometry)
  ST_GeometryType(
    ST_Difference(sl.segment_geom, COALESCE(alu.union_geom, ST_GeomFromText('POLYGON EMPTY', 4326)))
  ) LIKE 'ST_Line%'
  AND NOT ST_IsEmpty(
    ST_Difference(sl.segment_geom, COALESCE(alu.union_geom, ST_GeomFromText('POLYGON EMPTY', 4326)))
  );




  ----This approach is suitable if you only want the 100m segments that never touch any landcover. This will not return partial segments.
  ----
  WITH
  input_line AS (
    SELECT
      ST_SetSRID(
        ST_GeomFromText(
          'LINESTRING(48.535135 -20.568356, 48.535108 -20.569664, 48.534806 -20.571542, 48.534472 -20.574512, 48.5335 -20.577701)'
        ),
        4326
      ) AS geom
  ),
  line_properties AS (
    SELECT
      geom,
      ST_Length(geom::geography) AS total_length_meters,
      CEIL(ST_Length(geom::geography) / 100.0) AS num_segments
    FROM
      input_line
  ),
  segmented_lines AS (
    SELECT
      ST_LineSubstring(
        lp.geom,
        (n * 100.0) / lp.total_length_meters,
        LEAST(((n + 1) * 100.0) / lp.total_length_meters, 1.0)
      ) AS segment_geom,
      ROW_NUMBER() OVER (
        ORDER BY
          n
      ) AS segment_order
    FROM
      line_properties lp,
      generate_series(
        0,
        CAST(lp.num_segments - 1 AS int)
      ) AS n
    WHERE
      (n * 100.0) / lp.total_length_meters < 1.0
  )
SELECT
  sl.segment_order,
  sl.segment_geom,
  ST_Length(sl.segment_geom::geography) AS segment_length_meters
FROM
  segmented_lines sl
WHERE
  -- Check if the line segment is disjoint from ALL landcover polygons
  NOT EXISTS (
    SELECT
      1
    FROM
      sol.landcover lc
    WHERE
      ST_Intersects(sl.segment_geom, lc.geom)
  );