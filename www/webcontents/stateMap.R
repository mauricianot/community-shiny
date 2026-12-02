mapStates <- list(
  defaultLat = -20.984,
  defaultLng = 47.977,
  defaultZoom = 9,
  defaultBasemap = "OpenStreetMap.Mapnik",
  basemap = c("OpenStreetMap (OSM)", "Satellite"),
  basemapsList = list(
    list(label = "OpenStreetMap", value = "OpenStreetMap"),
    list(label = "Satellite", value = "Esri.WorldImagery"),
    list(label = "CartoDB", value = "CartoDB.Positron")
  ),
  defaultFit = list(
    xmin = 47.3314291057687413,
    ymin = -21.7256902509042860,
    xmax = 48.5993595497035926,
    ymax = -20.2115525758906109
  ),
  bounds <- list(
    c(47.3314291057687413, -21.7256902509042860),  # SouthWest
    c(48.5993595497035926, -20.2115525758906109)   # NorthEast
  ),
 
  mnj <- list(
    c(47.7339227380000537,-21.7256902509999534),
    c(48.4775465260000828,-20.7459182589999500)
  ),

   ifn <- list(
      c(47.3314291060001793,-21.6499809599999331),
      c(47.8909280430001303,-20.4916491259999241)
    ),

  nvr <- list(
    c(47.6453968450000929,-20.8600028859999647),
    c(48.5993595500000808,-20.2115525760000310)
    )
)
