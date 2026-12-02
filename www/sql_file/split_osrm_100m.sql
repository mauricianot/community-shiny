with xx as (
 SELECT 
	row_number() over() as id, 
	concat('track',t.gid) as track,
	ST_LineSubstring(t.geom, (100.00 * n.n::numeric)::double precision / t.length,
	CASE
	WHEN (100.00 * (n.n + 1)::numeric)::double precision < t.length THEN (100.00 * (n.n + 1)::numeric)::double precision / t.length
	ELSE 1::double precision
END) AS geom
FROM ( SELECT p.gid,
	  st_linemerge(p.geom) AS geom,
	  st_length(p.geom) AS length
	 FROM parcours p) t
CROSS JOIN generate_series(0, 10000) n(n)
WHERE ((n.n::numeric * 100.00)::double precision / t.length) < 1::double precision
) 
SELECT *,
CONCAT(track, '_', id) as track_id
FROM xx;