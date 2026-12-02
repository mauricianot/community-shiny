# to list Administratif
admToList_dis_com_fkt <- function(tbl_source, fld_query, xPos, mdg_code) {
  if (tbl_source == "commune"){
    flds <- "com, com_code"
  } else if (tbl_source == "fokontany"){
    flds <- "fkt, fkt_code"
  }else{
    flds <- "loc, loc_code"
  }
  # query
  query <- glue("SELECT {flds} 
    FROM admin.{tbl_source} 
    WHERE LEFT({fld_query}, {xPos}) = '{mdg_code}'"
  )

  result <- dbGetQuery(con, query)

  # build
  if (tbl_source == "commune"){
    result <- c(" " = "", setNames(result$com_code, result$com))
  }
  if (tbl_source == "fokontany"){
    result <- c(" " = "", setNames(result$fkt_code, result$fkt))
  }
  if (tbl_source == "localite"){
    result <- c(" " = "", setNames(result$loc_code, result$loc))
  }
  return(result)
}

admToList <- function(tbl_source, mdg_code) {
  if (is.null(tbl_source)) return(NULL)

  if (tbl_source == "commune"){
    query <- glue("SELECT * FROM (
      SELECT com, LEFT(fkt_code, 10) as com_code
          FROM admin.chef_lieu
          WHERE LEFT(fkt_code, 7) = '{mdg_code}' 
      ) xx GROUP BY com, com_code ORDER BY com 
    ")
    result <- dbGetQuery(con, query)
    result <- c(" " = "", setNames(result$com_code, result$com))
    return(result)
  } 
  if (tbl_source == "fokontany"){
    query <- glue("SELECT * FROM (
      SELECT fkt, fkt_code 
          FROM admin.chef_lieu
          WHERE LEFT(fkt_code, 10) =  '{mdg_code}' 
      ) xx GROUP BY fkt, fkt_code ORDER BY fkt 
    ")
    result <- dbGetQuery(con, query)
    result <- c(" " = "", setNames(result$fkt_code, result$fkt))
    return(result)
  } 
  return(NULL)  # fallback 
}

admToList_site_village <- function(selected_id, selected_id_site_village) {
  if (is.null(selected_id_site_village)) return(NULL)

  if (selected_id_site_village == "site"){
    query <- glue("SELECT fokontany as loc, concat(fkt_code, '_', site_code) as loc_code, st_x(geom) as lng , st_y(geom) as lat  
      FROM admin.chef_lieu
      WHERE fkt_code = '{selected_id}'
    ")
    result <- dbGetQuery(con, query)
    # return
    return(result)
  }
  if (selected_id_site_village == "village"){
    query <- glue("SELECT  loc, loc_code, st_x(geom) as lng , st_y(geom) as lat
      FROM admin.localite 
    WHERE loc_code LIKE '{selected_id}%'
    ")
    result <- dbGetQuery(con, query)
    # return
    return(result)
  }

  return(NULL)  # fallback if value is not 'site' or 'village'
}

# to list FS 
fsToList <- function(xPos, mdg_code) {
  # query
  query <- glue("SELECT fs as fs_nom, st_x(geom) as lng , st_y(geom) as lat ,  
    type as fs_type, fkt_code,
    concat(type, '_', fkt_code) as fs_code
    FROM admin.fs_site_fkt
    WHERE LEFT(fkt_code, {xPos}) = '{mdg_code}'
  ")

  result <- dbGetQuery(con, query)
  # keep lng lat for map
  # result <- c(" " = "", setNames(result$fkt_code, result$fs_nom))

  # return
  return(result)
}

update_fs_list <- function(xPos, selected_id, inputSelectFS, menuHere) {
  # get list of fs for sub SelectInput
  result_fs <- fsToList(xPos, selected_id)
  result_fs_SelectInput <- c(" " = "", setNames(result_fs$fs_code, result_fs$fs_nom))
  # update list fs
  updateSelectInput(session, inputSelectFS, choices = result_fs_SelectInput, selected = "")  
  # keep to load if need
  if (menuHere == "menu_11"){
    if (inputSelectFS == "nom_fs_depart") rvMarkers$fsData_depart <<- result_fs 
    if (inputSelectFS == "nom_fs_arrive") rvMarkers$fsData_arrive <<- result_fs 
  }
  if (menuHere == "menu_12"){
    rv_menu12$fsData_menu12 <<- result_fs 
  }
  
}

# to render district boundary on map
setDis_renderToMap <- function(selected_id, webMap) {
  if (!is.null(selected_id) && nzchar(selected_id)) {
    # load data from read_data.R
    disData <- getBounds("data/shape/03dis.geojson", selected_id)
    polygons_sf <<- disData$geo_data
    # make sure geometry is valid
    polygons_sf <- st_make_valid(polygons_sf)

    dis_xmin <- disData$dis_xmin
    dis_ymin <- disData$dis_ymin
    dis_xmax <- disData$dis_xmax
    dis_ymax <- disData$dis_ymax
        
    # to reduice pproximate degree offset
    # 1 km ≈ 0.009 degrees
    # 5 km ≈ 0.045 degrees
    # 3 km ≈ 0.027 degrees
    buffer_deg <- 0.027

    # Apply buffer inward
    adj_xmin <- dis_xmin + buffer_deg
    adj_ymin <- dis_ymin + buffer_deg
    adj_xmax <- dis_xmax - buffer_deg
    adj_ymax <- dis_ymax - buffer_deg

    # store for report
    rv$limite_polygon <- disData$geo_data
    rv$dis_xmin <- adj_xmin
    rv$dis_ymin <- adj_ymin
    rv$dis_xmax <- adj_xmax
    rv$dis_ymax <- adj_ymax

    # setMaxBounds and add polygons
    leafletProxy(webMap) %>%
      # clearGroup(selected_id) %>%
      clearShapes() %>%
      clearMarkers() %>%
      addPolygons(
        layerId = "dis_boundaries",
        data = polygons_sf,
        fillColor = "transparent",    
        color = "red",                 
        weight = 1,                    
        opacity = 1,                  
        fillOpacity = 0,
        label = ~dis,   
        popup = ~paste( "<strong>District: </strong>", dis ),
        options = pathOptions(interactive = FALSE)   # 👈 important raha cliquer-na eo amboniny 
      ) %>%
      fitBounds(adj_xmin, adj_ymin, adj_xmax, adj_ymax) 
      # %>% setMaxBounds(adj_xmin, adj_ymin, adj_xmax, adj_ymax)
    # end of map
  }
  else{
    # init the map
     leafletProxy(webMap) %>%
      clearShapes() %>%
      clearMarkers() %>%
      setView(lng = lngAt, lat = latAt, zoom = zoomAt)
  }
}

# init the map
initLeaflet <- function(){
    leaflet() %>%
    addTiles(group = "OpenStreetMap (OSM)") %>%
    addProviderTiles("Esri.WorldImagery", group = "Satellite") %>%
    addScaleBar(position = "bottomleft") %>%
    addFullscreenControl() %>%
    addResetMapButton() %>%
    addLayersControl(
      baseGroups = basemmap_mapSate,
      options = layersControlOptions(collapsed = FALSE)
    ) %>%
    setView(lng = lngAt, lat = latAt, zoom = zoomAt) %>% 
    fitBounds(xmin_mapState, ymin_mapState, xmax_mapState, ymax_mapState) 
    #  %>% setMaxBounds(xmin_mapState, ymin_mapState, xmax_mapState, ymax_mapState) 
}

# show fs on map
# Add markers to the map using leafletProxy once data is available
showFsOnMap <- function(webMap, pointGroup, dataFs){
     leafletProxy(webMap) %>%
      # clearMarkers(group = "data_points_fs_menu_12") %>%  
      clearGroup(pointGroup) %>%  
      addMarkers(
        data = dataFs,
        lng = ~lng,
        lat = ~lat,
        popup = ~paste("<b>FS Name:</b>", fs_nom, 
                        "<br><b>FS Type:</b>", fs_type),
        group = pointGroup 
      )
}

# for make icon
makeBase64Icon <- function(path) {
  img_data <- base64enc::dataURI(file = path, mime = "image/png")
  leaflet::makeIcon(
    iconUrl = img_data,
    iconWidth = 25,
    iconHeight = 30,
    iconAnchorX = 12.5,
    iconAnchorY = 30
  )
}

#iconRetinaUrl = "www/marker_blue@2x.png", # Optional: for high-res screens
makeSomeIcon <- function(url){
 iconX <- leaflet::makeIcon(
    iconUrl = url, 
    iconRetinaUrl = NULL,
    iconWidth = 25,
    iconHeight = 30,
    iconAnchorX = 12.5, 
    iconAnchorY = 30 
  )
  return(iconX)
}

awesomeIcon <- function(itsColor){
    mapIcon <- makeAwesomeIcon(
      icon = 'circle', 
      markerColor = itsColor, 
      library = "fa", 
      iconColor = "white"
    )
    return(mapIcon)
}