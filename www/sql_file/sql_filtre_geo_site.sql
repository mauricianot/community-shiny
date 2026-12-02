-- site
SELECT name, nature, ref, geom
FROM sol.residence r
WHERE EXISTS (
    SELECT 1
    FROM admin.distance_site d
    WHERE d.distance_m <= 5000 AND upper(d.site_proche)  = 'AMBALAMANASA' AND d.dis_code ='MG23207'
      AND ST_Contains(r.geom, ST_SetSRID(ST_MakePoint(d.lon_menage, d.lat_menage), 4326))
);

-- csb
SELECT name, nature, ref, geom
FROM sol.residence r
WHERE EXISTS (
    SELECT 1
    FROM admin.distance_csb d
    WHERE 
	d.distance_m <= 5000  AND UPPER(d.csb_proche) = 'CSB2 ANDRORANGAVOLA' AND d.dis_code = 'MG23206'
      AND ST_Contains(r.geom, ST_SetSRID(ST_MakePoint(d.lon_menage, d.lat_menage), 4326))


-- ========= or this
WITH distanceSite AS (
    SELECT time_no_rain, time_rain, distance_m, site_proche,
           lon_menage, lat_menage, commune, fokontany,
           lon_chef_lieu_site, lat_chef_lieu_site, batiment, population, dis_code
    FROM admin.distance_site
    WHERE distance_m <= 5000 AND upper(site_proche)  = 'AMBALAMANASA' AND dis_code ='MG23207'
)
SELECT landuse, name, nature, ref, geom
FROM sol.residence r
WHERE EXISTS (
    SELECT 1
    FROM distanceSite d
    WHERE ST_Contains(r.geom, ST_SetSRID(ST_MakePoint(d.lon_menage, d.lat_menage), 4326))
);
