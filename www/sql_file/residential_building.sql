CREATE TABLE IF NOT EXISTS sol.building as 
    SELECT building, landuse,  name, "natural" as nature, ref, way a geom
        FROM osm.planet_osm_polygon
    where building is not null;

CREATE TABLE IF NOT EXISTS sol.residence as 
    SELECT building, landuse,  name, "natural" as nature, ref, way as geom
        FROM osm.planet_osm_polygon
    where landuse = 'residential';


--- prepare IFANADIANA
SELECT distance, time_no_rain, time_rain, distance_m, lon_menage, lat_menage, csb_proche, fs_type, lon_csb, lat_csb, batiment, population, dis_code
 FROM admin.distance_csb
where dis_code ='MG23206';

SELECT village, csb_proche, distance_m, time_no_rain, time_rain, lon_menage, lat_menage, batiment, fokontany, commune, lon_csb, lat_csb, dis_code
	FROM osm.distance_csb_ifnd;

insert into  admin.distance_csb (time_no_rain, time_rain, distance_m,  lon_menage, lat_menage,  csb_proche, fs_type, batiment, lon_csb, lat_csb, dis_code)
SELECT time_no_rain, time_rain, distance_m,  lon_menage, lat_menage,  csb_proche,TRIM(LEFT(csb_proche, 4)) AS fs_type, batiment, lon_csb, lat_csb, dis_code
	FROM osm.distance_csb_ifnd;


SELECT distance, time_no_rain, time_rain, distance_m, site_proche, lon_menage, lat_menage, commune, fokontany, lon_chef_lieu_site, lat_chef_lieu_site, batiment, population, dis_code
	FROM admin.distance_site
where dis_code ='MG23206';

SELECT village, distance_m, site_proche, time_no_rain, time_rain, batiment, fokontany, commune, lon_site, lat_site, lon_menage, lat_menage, dis_code
	FROM osm.distance_site_ifnd;

insert into admin.distance_site (distance_m, time_no_rain, time_rain, site_proche, lon_menage, lat_menage, commune,  fokontany, lon_chef_lieu_site, lat_chef_lieu_site,  batiment, dis_code)
 SELECT distance_m, time_no_rain, time_rain, trim(SPLIT_PART(site_proche,'Site communautaire', 2 )) as site_proche, lon_menage, lat_menage, commune,  fokontany,  lon_site, lat_site,  batiment, dis_code
	FROM osm.distance_site_ifnd;

--set site_proche
update admin.distance_site aa
set site_proche = (SELECT fokontany FROM admin.chef_lieu bb
WHERE ST_X(bb.geom)= aa.lon_chef_lieu_site AND ST_y(bb.geom)= aa.lat_chef_lieu_site 
AND bb.fkt_code like  concat(aa.dis_code , '%') limit 1) 
where dis_code != 'MG23206' AND  site_proche  is null;

-- udpate commune, fokontany

-- MG23206 MG23207 MG23209
update admin.distance_csb aa set 
 commune = (SELECT com FROM admin.commune bb
		WHERE bb.com_code like  'MG23209%'
        AND ST_Contains(bb.geom, ST_SetSRID(ST_MakePoint(aa.lon_menage, aa.lat_menage), 4326)) limit 1),
 fokontany = (SELECT fkt FROM admin.fokontany bb
		WHERE bb.fkt_code like  'MG23209%'
        AND ST_Contains(bb.geom, ST_SetSRID(ST_MakePoint(aa.lon_menage, aa.lat_menage), 4326)) limit 1) 
WHERE aa.dis_code = 'MG23209';

-- MG23206 MG23207 MG23209
update admin.distance_csb aa set 
	commune_distance = (SELECT com FROM admin.commune bb
		WHERE bb.com_code like  'MG23209%'
		AND ST_Contains(bb.geom, ST_SetSRID(ST_MakePoint(aa.lon_csb, aa.lat_csb), 4326)) limit 1)
WHERE aa.dis_code = 'MG23209';


update admin.distance_site aa set 
	commune_distance = (SELECT com FROM admin.commune bb
		WHERE bb.com_code like  'MG23209%'
		AND ST_Contains(bb.geom, ST_SetSRID(ST_MakePoint(aa.lon_chef_lieu_site, aa.lat_chef_lieu_site), 4326)) limit 1)
WHERE aa.dis_code = 'MG23209';


update admin.distance_csb aa set 
	com_code = (SELECT com_code FROM admin.commune bb
		WHERE bb.com_code like  'MG23206%'
		AND ST_Contains(bb.geom, ST_SetSRID(ST_MakePoint(aa.lon_csb, aa.lat_csb), 4326)) limit 1)
WHERE aa.dis_code = 'MG23206';

update admin.distance_site aa set 
	com_code = (SELECT com_code FROM admin.commune bb
		WHERE bb.com_code like  'MG23206%'
		AND ST_Contains(bb.geom, ST_SetSRID(ST_MakePoint(aa.lon_chef_lieu_site, aa.lat_chef_lieu_site), 4326)) limit 1)
WHERE aa.dis_code = 'MG23206';

-- test
SELECT  distance_m, site_proche, lon_chef_lieu_site, lat_chef_lieu_site, batiment, population, dis_code,
(SELECT fokontany FROM admin.chef_lieu bb
WHERE ST_X(bb.geom)= lon_chef_lieu_site AND ST_y(bb.geom)= lat_chef_lieu_site 
	AND bb.fkt_code like  concat(aa.dis_code , '%') limit 1) as site_proche_2
	FROM admin.distance_site aa
where dis_code !='MG23206' LIMIT 10;
-- ifnd
SELECT  SPLIT_PART(village,'_', 1 ) as site, lon_site, lat_site,  dis_code --   fokontany, commune,
	FROM admin.distance_site_ifnd
group by   SPLIT_PART(village,'_', 1 ) lon_site, lat_site,  dis_code;


SELECT  trim(SPLIT_PART(site_proche,'Site communautaire', 2 )) as site,  lon_site, lat_site,  dis_code, fokontany, commune --   SPLIT_PART(village,'_', 1 ) as site, fokontany, commune,
	FROM admin.distance_site_ifnd
group by   trim(SPLIT_PART(site_proche,'Site communautaire', 2 )), lon_site, lat_site,  dis_code, fokontany, commune
order by lon_site, lat_site;

nextval('admin.chef_lieu_id_seq'::regclass)
-- prepare
CREATE SEQUENCE IF NOT EXISTS admin.chef_lieu_id_seq
    INCREMENT 1
    START 1
    MINVALUE 1
    MAXVALUE 2147483647
    CACHE 1;

ALTER SEQUENCE admin.chef_lieu_id_seq
    OWNED BY admin.chef_lieu.id;

ALTER SEQUENCE admin.chef_lieu_id_seq
    OWNER TO shiny;