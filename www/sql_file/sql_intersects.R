
# table sources
tbl_landcover <- "sol.landcover"
tbl_residence <- "sol.residence"
tbl_slope <- "raster.slope_03dis_b5km"
tbl_mnt <- "raster.mnt_03dis_b5km"
tbl_distance_csb <- "admin.distance_csb"
tbl_distance_site <- "admin.distance_site"
tbl_commune <- "admin.commune"
tbl_fokontany <- "admin.fokontany"
tbl_sites_ifnd <- "opti_communautaire.site_locations"
tbl_sites_mnj_nv <- "opti_communautaire.site_locations_mnj_nv"

sql_with_segments <- function(route_string){
  glue("
    WITH initial_line AS (
      SELECT ST_SetSRID(ST_GeomFromText('{route_string}'), 4326) AS geom
    ),
    line_info AS (
      SELECT geom, ST_Length(geom::geography) AS total_length_meters, 100.0 AS segment_length_meters
      FROM initial_line
    ),
    segment_geometries AS (
      SELECT
        n AS segment_id,
        ST_LineSubstring(
          li.geom,
          (n * li.segment_length_meters) / li.total_length_meters,
          LEAST(((n + 1) * li.segment_length_meters) / li.total_length_meters, 1.0)
        ) AS segment_geom,
        (n * li.segment_length_meters) AS start_meter,
        LEAST(((n + 1) * li.segment_length_meters), li.total_length_meters) AS end_meter
      FROM line_info li, generate_series(0, CEIL(li.total_length_meters / li.segment_length_meters)::int - 1) AS n
    )
    SELECT
      sg.segment_id,
      ST_AsText(sg.segment_geom) AS segment_wkt,
      sg.segment_geom AS geom,
      ST_XMin(ST_Envelope(sg.segment_geom)) AS bbox_xmin,
      ST_YMin(ST_Envelope(sg.segment_geom)) AS bbox_ymin,
      ST_XMax(ST_Envelope(sg.segment_geom)) AS bbox_xmax,
      ST_YMax(ST_Envelope(sg.segment_geom)) AS bbox_ymax,
      sg.start_meter,
      sg.end_meter
    FROM segment_geometries sg
    ORDER BY sg.segment_id;
  ")
}

# -- NULL AS gridvalue, but put  0 AS gridvalue, for NO INTERSECT
sql_with_landcover_ifnd <- function(segment_wkt) {
  glue("
    WITH CuttingLine AS (
      SELECT
        ST_GeomFromText('{segment_wkt}', 4326) AS line_geom,
        ST_Buffer(
            ST_GeomFromText('{segment_wkt}', 4326),
            0.000015
        ) AS buffer_geom
    ),
    IntersectingLandcoverGeoms AS (
        SELECT
            lc.geom
        FROM
            public.landcover AS lc,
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

    -- Main Query combining two SELECTs
    SELECT
        lc.id,
        -- lc.nature as nature,
        'nature' as nature,
        lc.gridcode,
        ST_Length(ST_Intersection(lc.geom, cl.line_geom), true) AS length_meters,
        ST_Intersection(lc.geom, cl.line_geom) AS geom
    FROM
        public.landcover AS lc,
        CuttingLine AS cl
    WHERE
        ST_Intersects(lc.geom, cl.buffer_geom)
        AND ST_GeometryType(ST_Intersection(lc.geom, cl.line_geom)) IN ('ST_LineString', 'ST_MultiLineString')
        AND NOT ST_IsEmpty(ST_Intersection(lc.geom, cl.line_geom))

    UNION

    SELECT
        ROW_NUMBER() OVER () + 100000 AS id, 
        'route normale' as nature,
        0 AS gridcode,
        ST_Length(non_intersecting_line_segment, true) AS length_meters,
        non_intersecting_line_segment AS geom
    FROM
        LineDifferenceDump
    WHERE
        ST_GeometryType(non_intersecting_line_segment) IN ('ST_LineString', 'ST_MultiLineString')
        AND NOT ST_IsEmpty(non_intersecting_line_segment);

  ")

}

sql_with_landcover <- function(segment_wkt) {
  glue("
    WITH CuttingLine AS (
      SELECT
        ST_GeomFromText('{segment_wkt}', 4326) AS line_geom,
        ST_Buffer(
            ST_GeomFromText('{segment_wkt}', 4326),
            0.000015
        ) AS buffer_geom
    ),
    IntersectingLandcoverGeoms AS (
        SELECT
            lc.geom
        FROM
            {tbl_landcover} AS lc,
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

    -- Main Query combining two SELECTs
    SELECT
        lc.id,
        lc.nature as nature,
        lc.gridvalue,
        ST_Length(ST_Intersection(lc.geom, cl.line_geom), true) AS length_meters,
        ST_Intersection(lc.geom, cl.line_geom) AS geom
    FROM
        {tbl_landcover} AS lc,
        CuttingLine AS cl
    WHERE
        ST_Intersects(lc.geom, cl.buffer_geom)
        AND ST_GeometryType(ST_Intersection(lc.geom, cl.line_geom)) IN ('ST_LineString', 'ST_MultiLineString')
        AND NOT ST_IsEmpty(ST_Intersection(lc.geom, cl.line_geom))

    UNION

    SELECT
        ROW_NUMBER() OVER () + 100000 AS id, 
        'route normale' as nature,
        0 AS gridvalue,
        ST_Length(non_intersecting_line_segment, true) AS length_meters,
        non_intersecting_line_segment AS geom
    FROM
        LineDifferenceDump
    WHERE
        ST_GeometryType(non_intersecting_line_segment) IN ('ST_LineString', 'ST_MultiLineString')
        AND NOT ST_IsEmpty(non_intersecting_line_segment);

  ")

}

sql_with_mnt3 <- function(segment_xmin, segment_xmax, segment_ymin, segment_ymax, maxElevation) {
 glue("
    WITH bbox AS (
      SELECT ST_MakeEnvelope({segment_xmin}, {segment_ymin}, {segment_xmax}, {segment_ymax}, 4326) AS geom
    ),
    clipped AS (
      SELECT ST_Clip(rast, 1, bbox.geom, TRUE) AS rast_clip
      FROM {tbl_mnt}, bbox
      WHERE ST_Intersects(rast, bbox.geom)
    )
    SELECT AVG(val) AS elev
    FROM (
      SELECT unnest(ST_DumpValues(rast_clip, 1)) AS val
      FROM clipped
    ) AS vals
    WHERE val BETWEEN 1 AND {maxElevation}
  ")
}

sql_with_slope <- function(segment_xmin, segment_xmax, segment_ymin, segment_ymax, maxElevation) {
 glue("
    WITH bbox AS (
      SELECT ST_MakeEnvelope({segment_xmin}, {segment_ymin}, {segment_xmax}, {segment_ymax}, 4326) AS geom
    ),
    clipped AS (
      SELECT ST_Clip(rast, 1, bbox.geom, TRUE) AS rast_clip
      FROM {tbl_slope}, bbox
      WHERE ST_Intersects(rast, bbox.geom)
    )
    SELECT AVG(val) AS pente
    FROM (
      SELECT unnest(ST_DumpValues(rast_clip, 1)) AS val
      FROM clipped
    ) AS vals
    WHERE val BETWEEN 1 AND {maxElevation}
  ")
}

#-- Ordering by position along the line for non-intersecting segments
# -- ilaina any anaty table export
sql_with_landcover_to_export <- function(segment_wkt) {
  glue("
    WITH CuttingLine AS (
        SELECT
            ST_GeomFromText('{segment_wkt}', 4326) AS line_geom,
            ST_Buffer(
                ST_GeomFromText('{segment_wkt}', 4326),
                0.000015
            ) AS buffer_geom
    ),
    IntersectingLandcoverGeoms AS (
        SELECT
            lc.geom
        FROM
            {tbl_landcover} AS lc,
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

    -- Main Query combining two SELECTs
    SELECT
        lc.id,
        lc.nature as nature,
        lc.gridvalue,
        ST_Length(ST_Intersection(lc.geom, cl.line_geom), true) AS length_meters,
        ST_Intersection(lc.geom, cl.line_geom) AS geom,
        ROW_NUMBER() OVER (
            ORDER BY ST_LineLocatePoint(cl.line_geom, ST_StartPoint(ST_Intersection(lc.geom, cl.line_geom)))  
        ) AS order_field
    FROM
        {tbl_landcover} AS lc,
        CuttingLine AS cl
    WHERE
        ST_Intersects(lc.geom, cl.buffer_geom)
        AND ST_GeometryType(ST_Intersection(lc.geom, cl.line_geom)) IN ('ST_LineString', 'ST_MultiLineString')
        AND NOT ST_IsEmpty(ST_Intersection(lc.geom, cl.line_geom))

    UNION

    SELECT
        ROW_NUMBER() OVER () + 100000 AS id, 
        'route normale' as nature,
        0 AS gridvalue,
        ST_Length(non_intersecting_line_segment, true) AS length_meters,
        non_intersecting_line_segment AS geom,
        ROW_NUMBER() OVER (
            ORDER BY ST_LineLocatePoint(cl.line_geom, ST_StartPoint(non_intersecting_line_segment))  
        ) AS order_field
    FROM
        LineDifferenceDump AS ld,
        CuttingLine AS cl
    WHERE
        ST_GeometryType(ld.non_intersecting_line_segment) IN ('ST_LineString', 'ST_MultiLineString')
        AND NOT ST_IsEmpty(ld.non_intersecting_line_segment)
  ")
}



# ==============================filtre menu_12 ==================================
sql_filtre_geo_commune <- function(dis_code,  tbl_prefix){
  tbl_source <- NULL
  if (tbl_prefix == "csb"){tbl_source <- "admin.distance_csb"}
  if (tbl_prefix == "site"){tbl_source <- "admin.distance_site"}
  glue("SELECT commune_distance as commune, com_code FROM {tbl_source}
    GROUP BY commune_distance, com_code, dis_code
    HAVING dis_code = '{dis_code}' ORDER BY commune_distance
  ")
}

sql_filtre_geo_csb <- function(com_code){
  glue("SELECT csb_proche FROM admin.distance_csb
    GROUP BY csb_proche, com_code 
    HAVING com_code = '{com_code}'
  ")
}

sql_filtre_geo_site <- function(com_code){
    glue("SELECT site_proche FROM admin.distance_site
    GROUP BY site_proche, com_code 
    HAVING com_code = '{com_code}'
  ")
}

sql_format_fld_mesure_mesur_value_multipleFALSE <- function(fld_mesure, mesure_value){
  # use swith numeric value convertir en meter et en minuite `5`, `10`
  if (fld_mesure == "distance") {
    fld_query <- switch(mesure_value,
      "5"  = "distance_m <= 5000",
      "10" = "distance_m > 5000 AND distance_m <= 10000",
      "15" = "distance_m > 10000 AND distance_m <= 15000",
      "20" = "distance_m > 15000 AND distance_m <= 20000",
      "25" = "distance_m > 20000 AND distance_m <= 25000",
      "30" = "distance_m > 25000 AND distance_m <= 30000",
      "31" = "distance_m > 30001",
      NULL  # default if no case matches
    )
    return(fld_query)
  }

  if (fld_mesure == "temps") {
    fld_query <- switch(mesure_value,
      "1" = "time_rain <= 60",
      "2" =  "time_rain > 60 AND time_rain <= 120",
      "4" = "time_rain > 120 AND time_rain <= 240",
      "6" = "time_rain > 240 AND time_rain <= 360",
      "10" = "time_rain > 360 AND time_rain <= 600",
      "11" = "time_rain > 601",
      NULL  # default if no case matches
    )
    return(fld_query)
  }
  
}


sql_format_fld_mesure_mesur_value <- function(fld_mesure, mesure_values, inWhere){
  # Determine the prefix for the field based on inWhere for geom
  # If more than one value, wrap them in parentheses and join with OR
  # Ensure mesure_values is numeric (in case input is strings)
  # Generate the SQL condition for each selected value
  # If there's only one selected value, return the condition directly, Combine conditions with OR

  field_prefix <- ifelse(inWhere == "map", "d.", "") 
  if (fld_mesure == "distance") {
    mesure_values <- as.numeric(mesure_values)
    conditions <- sapply(mesure_values, function(value) {
      switch(as.character(value),
        "5"  = paste0(field_prefix, "distance_m <= 5000"),
        "10" = paste0(field_prefix, "distance_m > 5000 AND ", field_prefix, "distance_m <= 10000"),
        "15" = paste0(field_prefix, "distance_m > 10000 AND ", field_prefix, "distance_m <= 15000"),
        "20" = paste0(field_prefix, "distance_m > 15000 AND ", field_prefix, "distance_m <= 20000"),
        "25" = paste0(field_prefix, "distance_m > 20000 AND ", field_prefix, "distance_m <= 25000"),
        "30" = paste0(field_prefix, "distance_m > 25000 AND ", field_prefix, "distance_m <= 30000"),
        "31" = paste0(field_prefix, "distance_m > 30001"),
        NULL  # default if no case matches
      )
    })

    if (length(mesure_values) == 1) {
      fld_query <- conditions
    } else {
      fld_query <- paste0("(", paste(conditions, collapse = " OR "), ")")
    }
    return(fld_query)
  }

  if (fld_mesure == "temps") {
    mesure_values <- as.numeric(mesure_values)
    conditions <- sapply(mesure_values, function(value) {
      switch(as.character(value),
        "1"  = paste0(field_prefix, "time_rain <= 60"),
        "2"  = paste0(field_prefix, "time_rain > 60 AND ", field_prefix, "time_rain <= 120"),
        "4"  = paste0(field_prefix, "time_rain > 120 AND ", field_prefix, "time_rain <= 240"),
        "6"  = paste0(field_prefix, "time_rain > 240 AND ", field_prefix, "time_rain <= 360"),
        "10" = paste0(field_prefix, "time_rain > 360 AND ", field_prefix, "time_rain <= 600"),
        "11" = paste0(field_prefix, "time_rain > 601"),
        NULL  # default if no case matches
      )
    })

    if (length(mesure_values) == 1) {
      fld_query <- conditions
    } else {
      fld_query <- paste0("(", paste(conditions, collapse = " OR "), ")")
    }
    return(fld_query)
  }
}

sql_format_fld_mesure_mesur_value_couleur <- function(fld_mesure){
  if (fld_mesure == "distance") {
    fld_query <- glue("CASE 
        WHEN d.distance_m <= 5000 THEN '{couleur_distances[7]}'
        WHEN d.distance_m > 5000 AND d.distance_m <= 10000 THEN '{couleur_distances[6]}'
        WHEN d.distance_m > 10000 AND d.distance_m <= 15000 THEN '{couleur_distances[5]}'
        WHEN d.distance_m > 15000 AND d.distance_m <= 20000 THEN '{couleur_distances[4]}'
        WHEN d.distance_m > 20000 AND d.distance_m <= 25000 THEN '{couleur_distances[3]}'
        WHEN d.distance_m > 25000 AND d.distance_m <= 30000 THEN '{couleur_distances[2]}'
        WHEN d.distance_m > 30001 THEN '{couleur_distances[1]}'
        ELSE '#232636'
      END AS distance_category,

      CASE 
        WHEN d.distance_m <= 5000 THEN '0 - 5km'
        WHEN d.distance_m > 5000 AND d.distance_m <= 10000 THEN '5 - 10km'
        WHEN d.distance_m > 10000 AND d.distance_m <= 15000 THEN '10 - 15km'
        WHEN d.distance_m > 15000 AND d.distance_m <= 20000 THEN '15 - 20km'
        WHEN d.distance_m > 20000 AND d.distance_m <= 25000 THEN '20 - 25km'
        WHEN d.distance_m > 25000 AND d.distance_m <= 30000 THEN '25 - 30km'
        WHEN d.distance_m > 30001 THEN 'plus_30km'
        ELSE 'Autres'
      END AS classe
    ")
    return(fld_query)
  }

  if (fld_mesure == "temps") {
    fld_query <- glue("CASE 
        WHEN d.time_rain <= 60 THEN '{couleur_temps[6]}'
        WHEN d.time_rain > 60 AND d.time_rain <= 120 THEN '{couleur_temps[5]}'
        WHEN d.time_rain > 120 AND d.time_rain <= 240 THEN '{couleur_temps[4]}'
        WHEN d.time_rain > 240 AND d.time_rain <= 360 THEN '{couleur_temps[3]}'
        WHEN d.time_rain > 360 AND d.time_rain <= 600 THEN '{couleur_temps[2]}'
        WHEN d.time_rain > 601 THEN '{couleur_temps[1]}'
        ELSE '#232636'
      END AS distance_category,

      CASE 
        WHEN d.time_rain <= 60 THEN '0 - 1hr'
        WHEN d.time_rain > 60 AND d.time_rain <= 120 THEN '1 - 2hrs'
        WHEN d.time_rain > 120 AND d.time_rain <= 240 THEN '2 - 4hrs'
        WHEN d.time_rain > 240 AND d.time_rain <= 360 THEN '4 - 6hrs'
        WHEN d.time_rain > 360 AND d.time_rain <= 600 THEN '6 - 10hrs'
        WHEN d.time_rain > 601 THEN 'plus_10hrs'
        ELSE 'Autres'
      END AS classe
    ")
    return(fld_query)
  }
}

# csb_proche, site_proche map
sql_filtre_geo_map_csb_noCOLOR <- function(fld_mesure, mesure_value, proche_value, dis_code){
  fld_query <- sql_format_fld_mesure_mesur_value(fld_mesure, mesure_value, "map")
  # ST_AsText(geom) as geom
  proche_value <- toupper(trimws(proche_value))
  # check "'" in string
  proche_value_safe <- gsub("'", "''", proche_value) # chartr

  glue("SELECT ROW_NUMBER() OVER () AS id, geom
    FROM {tbl_residence} r
    WHERE EXISTS (
      SELECT 1
      FROM {tbl_distance_csb} d
      WHERE {fld_query}  AND upper(d.csb_proche)  = '{proche_value_safe}' AND d.dis_code ='{dis_code}'
        AND ST_Contains(r.geom, ST_SetSRID(ST_MakePoint(d.lon_menage, d.lat_menage), 4326))
    )
  ")
}

sql_filtre_geo_map_site_noCOLOR <- function(fld_mesure, mesure_value, proche_value, dis_code){
  fld_query <- sql_format_fld_mesure_mesur_value(fld_mesure, mesure_value, "map")
  # ST_AsText(geom) as geom
  proche_value <- toupper(trimws(proche_value))
  # check "'" in string
  proche_value_safe <- gsub("'", "''", proche_value) # chartr

  glue("SELECT ROW_NUMBER() OVER () AS id, geom
    FROM {tbl_residence} r
    WHERE EXISTS (
      SELECT 1
      FROM {tbl_distance_site} d
      WHERE {fld_query} AND upper(d.site_proche)  = '{proche_value_safe}' AND d.dis_code ='{dis_code}'
        AND ST_Contains(r.geom, ST_SetSRID(ST_MakePoint(d.lon_menage, d.lat_menage), 4326))
    )
  ")
}

sql_filtre_geo_map_csb <- function(fld_mesure, mesure_value, proche_value, dis_code){
  fld_query <- sql_format_fld_mesure_mesur_value(fld_mesure, mesure_value, "map")
  fld_query_couleur <- sql_format_fld_mesure_mesur_value_couleur(fld_mesure)
  # ST_AsText(geom) as geom
  proche_value <- toupper(trimws(proche_value))
  # check "'" in string
  proche_value_safe <- gsub("'", "''", proche_value) # chartr

  glue("SELECT ROW_NUMBER() OVER (ORDER BY subquery.classe) AS id, 
    subquery.distance_category AS couleur,
    subquery.classe AS classe,
    r.geom
    FROM {tbl_residence} r
    JOIN (
      SELECT 
        d.lon_menage, d.lat_menage,
        {fld_query_couleur}
      FROM {tbl_distance_csb} d
      WHERE {fld_query}  AND upper(d.csb_proche) = '{proche_value_safe}' AND d.dis_code ='{dis_code}'
    ) AS subquery
    ON ST_Contains(r.geom, ST_SetSRID(ST_MakePoint(subquery.lon_menage, subquery.lat_menage), 4326))
  ")
}

sql_filtre_geo_map_site <- function(fld_mesure, mesure_value, proche_value, dis_code){
  fld_query <- sql_format_fld_mesure_mesur_value(fld_mesure, mesure_value, "map")
  fld_query_couleur <- sql_format_fld_mesure_mesur_value_couleur(fld_mesure)
  # ST_AsText(geom) as geom
  proche_value <- toupper(trimws(proche_value))
  # check "'" in string
  proche_value_safe <- gsub("'", "''", proche_value) # chartr

  glue("SELECT ROW_NUMBER() OVER (ORDER BY subquery.classe) AS id, 
    subquery.distance_category AS couleur,
    subquery.classe AS classe,
    r.geom
    FROM {tbl_residence} r
    JOIN (
      SELECT 
        d.lon_menage, d.lat_menage,
        {fld_query_couleur}
      FROM {tbl_distance_site} d
      WHERE {fld_query} AND upper(d.site_proche)  = '{proche_value_safe}' AND d.dis_code ='{dis_code}'
    ) AS subquery
    ON ST_Contains(r.geom, ST_SetSRID(ST_MakePoint(subquery.lon_menage, subquery.lat_menage), 4326))
  ")
}

# csb_proche, site_proche table
sql_filtre_geo_table_csb <- function(fld_mesure, mesure_value, proche_value, dis_code){
  fld_query <- sql_format_fld_mesure_mesur_value(fld_mesure, mesure_value, "table")

  proche_value <- toupper(trimws(proche_value))
  # check "'" in string
  proche_value_safe <- gsub("'", "''", proche_value) # chartr

  glue("SELECT ROW_NUMBER() OVER (ORDER BY distance_m, commune, fokontany) AS id, distance_m, time_no_rain, time_rain, lon_menage, lat_menage, csb_proche as position_depart, batiment, population, commune, fokontany, dis_code, lon_csb as lon_center, lat_csb as lat_center, fs_type
      FROM {tbl_distance_csb}
    WHERE {fld_query} AND UPPER(csb_proche) = '{proche_value_safe}' AND dis_code = '{dis_code}'
  ")
}

sql_filtre_geo_table_site <- function(fld_mesure, mesure_value, proche_value, dis_code){
  fld_query <- sql_format_fld_mesure_mesur_value(fld_mesure, mesure_value, "table")

  proche_value <- toupper(trimws(proche_value))
  # check "'" in string
  proche_value_safe <- gsub("'", "''", proche_value) # chartr

  glue("SELECT ROW_NUMBER() OVER (ORDER BY distance_m, commune, fokontany) AS id, distance_m, time_no_rain, time_rain, lon_menage, lat_menage, site_proche as position_depart, batiment, population, commune, fokontany, dis_code, lon_chef_lieu_site as lon_center, lat_chef_lieu_site as lat_center
      FROM {tbl_distance_site}
    WHERE  {fld_query} AND  upper(site_proche)  = '{proche_value_safe}' AND dis_code ='{dis_code}'
  ")
}

# --- ============== lister com menu_13
sql_all_com_menu13 <- function(dis_code, table_position){
  tbl_query <- ifelse(table_position == "csb", "distance_csb", "distance_site")
  glue("SELECT upper(commune) as commune
    FROM admin.{tbl_query} 
    GROUP BY  commune, dis_code 
    HAVING dis_code = '{dis_code}'
    ORDER BY commune
  ")
}

# --- ============== filter on menu_13
sql_filtre_attribution_distance <- function(dis_code, limit_admin, table_position, isCOMFilter, com_value){
  tbl_query <- ifelse(table_position == "csb", "distance_csb", "distance_site")
  fld_query <- ifelse(limit_admin == "com", "commune", "commune, fokontany") #com, fkt
  proche_value <- toupper(trimws(com_value))
  fld_filter <- if (isTRUE(isCOMFilter)) glue(" AND  upper(commune) = '{proche_value}'") else ""

 
  glue("WITH dis_table_source as (
    SELECT * FROM admin.{tbl_query} 
      WHERE dis_code = '{dis_code}' {fld_filter} 
    )
    SELECT
      ROW_NUMBER() OVER (ORDER BY {fld_query}) AS id, 
      {fld_query},
      ROUND(100.0 * SUM(population) FILTER (WHERE distance_m BETWEEN 0 AND 5000) / SUM(population), 2) AS de_0_5km,
      ROUND(100.0 * SUM(population) FILTER (WHERE distance_m BETWEEN 5000 AND 10000) / SUM(population), 2) AS de_5_10km,
      ROUND(100.0 * SUM(population) FILTER (WHERE distance_m BETWEEN 10000 AND 15000) / SUM(population), 2) AS de_10_15km,
      ROUND(100.0 * SUM(population) FILTER (WHERE distance_m BETWEEN 15000 AND 20000) / SUM(population), 2) AS de_15_20km,
      ROUND(100.0 * SUM(population) FILTER (WHERE distance_m BETWEEN 20000 AND 25000) / SUM(population), 2) AS de_20_25km,
      ROUND(100.0 * SUM(population) FILTER (WHERE distance_m BETWEEN 25000 AND 30000) / SUM(population), 2) AS de_25_30km,
      ROUND(100.0 * SUM(population) FILTER (WHERE distance_m > 30000) / SUM(population), 2) AS sup_30km
    FROM dis_table_source
    GROUP BY {fld_query} 
    ORDER BY {fld_query}
  ")
}

sql_filtre_attribution_temps <- function(dis_code, limit_admin, table_position, rain_position, isCOMFilter, com_value){
  tbl_query <- ifelse(table_position == "csb", "distance_csb", "distance_site")
  fld_query <- ifelse(limit_admin == "com", "commune", "commune, fokontany")
  fld_sum <- ifelse(rain_position == "no_rain", "time_no_rain", "time_rain")
  proche_value <- toupper(trimws(com_value))
  fld_filter <- if (isTRUE(isCOMFilter)) glue(" AND upper(commune) = '{proche_value}'") else ""
 
  glue("WITH dis_table_source as (
    SELECT * FROM admin.{tbl_query} 
      WHERE dis_code = '{dis_code}' {fld_filter} 
    )
    SELECT
      ROW_NUMBER() OVER (ORDER BY {fld_query}) AS id, 
      {fld_query},
      ROUND(100.0 * SUM(population) FILTER (WHERE {fld_sum} BETWEEN 0 AND 60) / SUM(population), 2) AS de_0_1hr,
      ROUND(100.0 * SUM(population) FILTER (WHERE {fld_sum} BETWEEN 60 AND 120) / SUM(population), 2) AS de_1_2hrs,
      ROUND(100.0 * SUM(population) FILTER (WHERE {fld_sum} BETWEEN 120 AND 240) / SUM(population), 2) AS de_2_4hrs,
      ROUND(100.0 * SUM(population) FILTER (WHERE {fld_sum} BETWEEN 240 AND 360) / SUM(population), 2) AS de_4_6hrs,
      ROUND(100.0 * SUM(population) FILTER (WHERE {fld_sum} BETWEEN 360 AND 600) / SUM(population), 2) AS de_6_10hrs,
      ROUND(100.0 * SUM(population) FILTER (WHERE {fld_sum} > 600) / SUM(population), 2) AS sup_10hrs
    FROM dis_table_source
    GROUP BY {fld_query} 
    ORDER BY {fld_query}
  ")
}

# --- ============== filter on menu_13 si SUM
sql_filtre_attribution_distance_sum <- function(dis_code, limit_admin, table_position){
  tbl_query <- ifelse(table_position == "csb", "distance_csb", "distance_site")
  fld_query <- ifelse(limit_admin == "com", "commune", "commune, fokontany") #com, fkt
 
  glue("WITH dis_table_source as (
    SELECT * FROM admin.{tbl_query} 
      WHERE dis_code = '{dis_code}'
    )
    SELECT
      ROW_NUMBER() OVER (ORDER BY {fld_query}) AS id, 
      {fld_query},
      SUM(population) FILTER (WHERE distance_m BETWEEN 0 AND 5000) de_0_5km,
      SUM(population) FILTER (WHERE distance_m BETWEEN 5000 AND 10000) de_5_10km,
      SUM(population) FILTER (WHERE distance_m BETWEEN 10000 AND 15000) de_10_15km,
      SUM(population) FILTER (WHERE distance_m BETWEEN 15000 AND 20000) de_15_20km,
      SUM(population) FILTER (WHERE distance_m BETWEEN 20000 AND 25000) de_20_25km,
      SUM(population) FILTER (WHERE distance_m BETWEEN 25000 AND 30000) de_25_30km,
      SUM(population) FILTER (WHERE distance_m > 30000) sup_30km,
      SUM(population) AS distance_totale
    FROM dis_table_source
    GROUP BY {fld_query} 
    ORDER BY {fld_query}
  ")
}

sql_filtre_attribution_temps_sum <- function(dis_code, limit_admin, table_position, rain_position){
  tbl_query <- ifelse(table_position == "csb", "distance_csb", "distance_site")
  fld_query <- ifelse(limit_admin == "com", "commune", "commune, fokontany")
  fld_sum <- ifelse(rain_position == "no_rain", "time_no_rain", "time_rain")
 
  glue("WITH dis_table_source as (
    SELECT * FROM admin.{tbl_query} 
      WHERE dis_code = '{dis_code}'
    )
    SELECT
      ROW_NUMBER() OVER (ORDER BY {fld_query}) AS id, 
      {fld_query},
      SUM(population) FILTER (WHERE {fld_sum} BETWEEN 0 AND 60) de_0_1hr,
      SUM(population) FILTER (WHERE {fld_sum} BETWEEN 60 AND 120) de_1_2hrs,
      SUM(population) FILTER (WHERE {fld_sum} BETWEEN 120 AND 240) de_2_4hrs,
      SUM(population) FILTER (WHERE {fld_sum} BETWEEN 240 AND 360) de_4_6hrs,
      SUM(population) FILTER (WHERE {fld_sum} BETWEEN 360 AND 600) de_6_10hrs,
      SUM(population) FILTER (WHERE {fld_sum} > 600) sup_10hrs,
      SUM(population) AS temps_total
    FROM dis_table_source
    GROUP BY {fld_query} 
    ORDER BY {fld_query}
  ")
}

# --- ============== lister csb menu_13
sql_all_csb_menu13 <- function(dis_code){
  glue("SELECT csb_proche, lon_csb as lon, lat_csb as lat, fs_type 
    FROM {tbl_distance_csb}
    GROUP BY csb_proche, lon_csb, lat_csb, dis_code, fs_type 
    HAVING dis_code = '{dis_code}'
    ORDER BY csb_proche
  ")
}

# --- ============== lister site menu_13
sql_all_site_menu13 <- function(dis_code){
  glue("SELECT site_proche, lon_chef_lieu_site as lon, lat_chef_lieu_site as lat 
    FROM {tbl_distance_site}
    GROUP BY site_proche, lon_chef_lieu_site, lat_chef_lieu_site, dis_code
    HAVING dis_code = '{dis_code}'
    ORDER BY site_proche
  ")
}

# --- ============== filter on menu_31
sql_load_com_on_map <- function(dis_code){
  glue("SELECT id, com_code, com, geom
    FROM {tbl_commune}
    WHERE com_code LIKE '{dis_code}%'
  ")
}

sql_load_fkt_on_map <- function(dis_code){
  glue("SELECT id, fkt, fkt_code, geom
    FROM {tbl_fokontany}
    WHERE fkt_code LIKE '{dis_code}%'
  ")
}


sql_site_ifnd <- function(){
  glue("SELECT id, comm_fkt, lon, lat, site_type, color, dis_code
	  FROM {tbl_sites_ifnd}
  ")
}

sql_site_ifnd_above <- function(fkt_value){
  glue("SELECT id, comm_fkt, lon, lat, site_type, color, dis_code
	  FROM {tbl_sites_ifnd}
    WHERE comm_fkt LIKE '%{fkt_value}'
  ")
}

sql_site_mnj_nv <- function(dis_code){
  glue("SELECT id, comm_fkt, lon, lat,   
    (case
      WHEN distance_rank = 1 THEN '1er choix'
      WHEN distance_rank = 2 THEN '2e choix'
      WHEN distance_rank = 3 THEN '3e choix'
      ELSE 'others'
    end) as site_type,
    (case
      WHEN distance_rank = 1 THEN '#233444'
      WHEN distance_rank = 2 THEN '#FC4F1E'
      WHEN distance_rank = 3 THEN '#92CB53'
      ELSE 'red'
    end) as color, num_buildings as nbre_batiments,  dist_wt as distance,
    dis_code 
	  FROM {tbl_sites_mnj_nv}
    WHERE dis_code = '{dis_code}' 
    AND distance_rank IN (1, 2, 3)
  ")
}

sql_route_current <- function(fkt_value){
  glue("SELECT id, comm_fkt, site_type, geom 
    FROM opti_communautaire.routes_current
  WHERE comm_fkt LIKE '%{fkt_value}'
  ")
}

sql_route_optimal <- function(fkt_value){
  glue("SELECT id, comm_fkt, site_type, geom
    FROM opti_communautaire.routes_optimal
  WHERE comm_fkt LIKE '%{fkt_value}'
  ")
}

sql_route_second <- function(fkt_value){
  glue("SELECT id, comm_fkt, site_type, geom
    FROM opti_communautaire.routes_second
  WHERE comm_fkt LIKE '%{fkt_value}'
  ")
}

