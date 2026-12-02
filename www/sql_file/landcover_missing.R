# 0.000015 equiv 4meters
sql_no_landcover <- function(route_wkt) {
  sprintf("
    WITH CuttingLine AS (
        SELECT
            ST_GeomFromText('%s', 4326) AS line_geom,
            ST_Buffer(
                ST_GeomFromText('%s', 4326),
                0.000015
            ) AS buffer_geom
    ),
    IntersectingLandcoverGeoms AS (
        SELECT
            lc.geom
        FROM
            sol.landcover AS lc,
            CuttingLine AS cl
        WHERE
            ST_Intersects(lc.geom, cl.line_geom)
    ),
    UnionedLandcoverArea AS (
        SELECT
            COALESCE(ST_Union(geom), ST_GeomFromText('POLYGON EMPTY', 4326)) AS union_geom
        FROM
            IntersectingLandcoverGeoms
    ),
    LineDifferenceDump AS (
        SELECT
            (ST_Dump(
                ST_Difference(cl.line_geom, ula.union_geom)
            )).geom AS non_intersecting_line_segment
        FROM
            CuttingLine AS cl,
            UnionedLandcoverArea AS ula
    )
    SELECT
        ROW_NUMBER () OVER () as id,
        ST_Length(non_intersecting_line_segment, true) AS length_meters,
        non_intersecting_line_segment as geom
    FROM
        LineDifferenceDump
    WHERE
        ST_GeometryType(non_intersecting_line_segment) IN ('ST_LineString', 'ST_MultiLineString')
        AND NOT ST_IsEmpty(non_intersecting_line_segment)"  , route_wkt, route_wkt)
}


