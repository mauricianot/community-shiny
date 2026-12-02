# 0.000015 equiv 4meters
sql_with_landcover <- function(route_wkt) {
  sprintf("
    WITH CuttingLine AS (
        SELECT
            ST_GeomFromText('%s', 4326) AS line_geom,
            ST_Buffer(
                ST_GeomFromText('%s', 4326),
                0.000015
            ) AS buffer_geom
    )
    SELECT
        lc.id,
        lc.gridvalue,
        ST_Length(ST_Intersection(lc.geom, cl.line_geom), true) AS length_meters,
        ST_Intersection(lc.geom, cl.line_geom) AS geom
    FROM
        sol.landcover AS lc,
        CuttingLine AS cl
    WHERE
        ST_Intersects(lc.geom, cl.buffer_geom)
        AND ST_GeometryType(ST_Intersection(lc.geom, cl.line_geom)) IN ('ST_LineString', 'ST_MultiLineString')
        AND NOT ST_IsEmpty(ST_Intersection(lc.geom, cl.line_geom))
    ORDER BY lc.id", route_wkt, route_wkt)
}
