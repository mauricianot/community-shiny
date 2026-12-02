# ----================== variables =============
# osrm API
osrm_url <- "http://osrm-routed:5000/route/v1/driving/"
osrm_args <- "?skip_waypoints=true&geometries=geojson"

rvMarkers <- reactiveValues(
  locData_depart = NULL,
  locData_arrive = NULL,
  fsData_depart = NULL, 
  fsData_arrive = NULL,
)

polygons_sf <- NULL
map_ready <- reactiveVal(FALSE) 
route_value <- reactiveVal(FALSE) 

# Define multipliers (keep this, it's independent of data loading)
landcover_multipliers <- c(
  "0" = 1.0,  # No change no intersect
  "1" = 1.0,  # No change
  "2" = 1.1,  # 10% slower
  "3" = 1.25, # 25% slower
  "4" = 1.5,  # 50% slower
  "5" = 2.0,  # Twice as slow
  "6" = 3.0   # Three times as slow
)

landcover_value_intial <- c(
  "0" = "route normale", 
  "1" = "Zone_Habitation", 
  "2" = "Eau_de_surface",  
  "3" = "Foret_dense", 
  "4" = "Riziere",  
  "5" = "Savane_Arboree", 
  "6" = "Eau_de_surface" 
)

# Define landcover_value  
landcover_value <- c(
  "0" = "Zone_Habitation", # tsy nandalo
  "1" = "Zone_Habitation", 
  "2" = "Eau_de_surface",  
  "3" = "Foret_dense", 
  "4" = "Riziere",  
  "5" = "Savane_Arboree", 
  "6" = "Eau_de_surface"
)
# --- Reactive values to store click coordinates and map state ---
rv <- reactiveValues(
  click_count = 0,
  pos_a = NULL,
  pos_b = NULL,
  point_a = NULL,
  point_b = NULL,
  point_a_choix = NULL,
  point_b_choix = NULL,
  point_a_fs_type = NULL,
  point_b_fs_type = NULL,
  route_polyline = NULL,
  limite_polygon = NULL,
  route_data_for_export = NULL ,
  dis_xmin = NULL,
  dis_ymin = NULL,
  dis_xmax = NULL,
  dis_ymax = NULL,

  rt_xmin = NULL,
  rt_ymin = NULL,
  rt_xmax = NULL,
  rt_ymax = NULL
)

# ----==================build marker =============
# addMarkers()
iconA <- makeSomeIcon(iconGreen) 
iconB <- makeSomeIcon(iconRed) 

icon_CSB1 <- makeSomeIcon(iconCSB1) 
icon_CSB2 <- makeSomeIcon(iconCSB2) 

# Predict using pre-loaded model
model.test <- readRDS("data/model/model_pied.rds")

# need to re-fit GAM model before predicting
modelPredict <- gam(
  speed ~ s(slope) + rain + categorydistance + occupation + individual,
  data = model.test  
)

# --- ===============Callback Functions ===================
# to get fokontany from coordinates
get_fokontany <- function(lng, lat) {
  req(fokontany_sf)
  
  point_sf <- st_point(c(lng, lat)) %>%
    st_sfc(crs = 4326)
  
  intersects_idx <- st_intersects(point_sf, fokontany_sf(), sparse = FALSE)
  
  if (any(intersects_idx)) {
    fkt_value <- fokontany_sf()$fkt[intersects_idx][1]
    return(fkt_value)
  } else {
    return("N/A")
  }
}

# convert osrm coordinates to wkt
convert_to_linestring <- function(coords) { 
  listx <- list()
  for (i in 1:nrow(coords)) {
    valx <- paste(coords[i, 1], coords[i, 2], sep = " ")
    listx[[i]] <- valx
  }
  # convert to string
  linestring <- paste0("LINESTRING(", paste(listx, collapse = ", "), ")")
  return(linestring)
}

# for building model GAM
format_seconds <- function(segondra){
  total_seconds <- round(segondra * 60)
  hours <- total_seconds %/% 3600
  minutes <- (total_seconds %% 3600) %/% 60
  seconds <- total_seconds %% 60
  formatted_duration <- sprintf("%02dh:%02dmn:%02ds", hours, minutes, seconds)
  return(formatted_duration)
}

process_segment_predict <- function(district_id, rvSegment, nom_track, line_length_meters, speed_choice, segment_wkt, segment_xmin, segment_xmax, segment_ymin, segment_ymax, conn) {
  length_segments = 100
  maxElevation <- 4000
  duration_track <- 0

  # district_id = "MG23206" (IFANADIANA)
  query_landcover <- if (district_id == "MG23206") {
    sql_with_landcover_ifnd(segment_wkt)
  } else {
    sql_with_landcover(segment_wkt)
  }

  query_mnt3 <- sql_with_mnt3(segment_xmin, segment_xmax, segment_ymin, segment_ymax, maxElevation)
  query_slope <- sql_with_slope(segment_xmin, segment_xmax, segment_ymin, segment_ymax, maxElevation)
  # -- run query
  landcover_segment <- st_read(conn, query = query_landcover, quiet = TRUE)
  mnt3_segment <- dbGetQuery(conn, query_mnt3)
  slope_segment <- dbGetQuery(conn, query_slope)

  # assure elevation & pente length(mnt3_segment$elev)
  elev_segment <- if (is.null(mnt3_segment) || nrow(mnt3_segment) == 0) NA_real_ else mnt3_segment$elev[1]
  pente_segment <- if (is.null(slope_segment) || nrow(slope_segment) == 0) NA_real_ else slope_segment$pente[1]
  # check for elevation
  elevation_factor <- case_when(
    elev_segment > 1200 ~ 1.75, # Highlands
    elev_segment > 800  ~ 1.5,  # Highlands
    elev_segment > 500  ~ 1.25, # Moderate hills
    elev_segment > 100  ~ 1.15, # Moderate hills
    elev_segment > 50   ~ 1.05, # Slight slope
    elev_segment < 50   ~ 1.0, # very Slight slope
    TRUE  ~ 1.0
  )
 
  # check for pente
  slope_factor <- case_when(
    pente_segment > 100 & pente_segment <= 150  ~ 1.25, # Very strong slopes
    pente_segment > 70  & pente_segment <= 100  ~ 1.15, # Strong slopes
    pente_segment > 30  & pente_segment <= 70   ~ 1.05, # Moderate slopes
    pente_segment > 0   & pente_segment <= 30   ~ 1.0,  # Horizontal
    TRUE ~ 1.0
  )
  
  # ---- ====== value for predict
  prediction_list <- list() 
  predicted_segment_dry <- c()  
  predicted_segment_rain <- c() 
  # rain: 0 = dry, 1 = rain
  # individual: "speed" → "paysan"
  individual <- ifelse(speed_choice == "speed", "paysan", "normal")

  # check landcover
  for (i in seq_len(nrow(landcover_segment))) {
    track <- paste0(nom_track, "_", i)
    x <- landcover_segment[i,]
    x_length <- as.numeric(x$length_meters)
    x_nature <- as.character(x$nature)
    # x_gridvalue <- as.character(x$gridvalue)
    # pour IFANADIANA
    x_gridvalue <- if (district_id == "MG23206") {
        x_gridvalue <- as.character(x$gridcode)
    } else {
      x_gridvalue <- as.character(x$gridvalue)
    }
    occupation <- landcover_value[[x_gridvalue]]

    # --- ====== Build prediction_data ---
    # categorydistance <- cut(x_length, breaks = c(0, 13, 22.9),  labels = c("[0,13]", "[13,22.9]"),  include.lowest = TRUE)
    # categorydistance
    categorydistance  <- "[0,13]"
    if (x_length <= 13 ){
      categorydistance  <- "[0,13]"
    }
    if (x_length > 13 &  x_length <= 22.9 ){
      categorydistance  <- "(13,22.9]"
    }
    if (x_length > 22.9 ){
      categorydistance  <- "(13,22.9]"
    }
    
    # -- model for GAM predict
    prediction_row <- data.frame(
      slope = slope_factor,
      elevation = elevation_factor,
      occupation = factor(occupation, levels = c("Savane_Arboree", "Foret_dense", "Zone_Habitation",  "Riziere", "Eau_de_surface", "Mixte")),
      categorydistance = factor(categorydistance, levels = c("[0,13]", "(13,22.9]")), 
      individual = factor(individual,  levels = c("normal", "paysan"))
    )
    
    # Add dry-season scenario
    prediction_segment_dry <- prediction_row
    prediction_segment_dry$rain <- min(model.test$rain) # factor(0, levels = c(0, 1))

    # Add rainy-season scenario
    prediction_segment_rain <- prediction_row
    prediction_segment_rain$rain <-  max(model.test$rain) # factor(1, levels = c(0, 1))

    # Predict for both cases
    speed_dry <- predict(modelPredict, newdata = prediction_segment_dry)
    speed_rain <- predict(modelPredict, newdata = prediction_segment_rain)

    duree_segement_hms_dray <- format_duration(speed_dry)
    duree_segement_hms_rain <- format_duration(speed_rain)

    # store for export & add others elements 
    prediction_export <- data.frame(
      track = track,
      occupation = x_nature,
      distance = round(x_length, 2),
      pente = slope_factor,
      elevation = elev_segment,
      individual = individual,
      speed_rain = speed_rain,
      speed_dry  = speed_dry,
      duree_rain = duree_segement_hms_rain,
      duree_dry  = duree_segement_hms_dray
    )
    #combine
    predicted_segment_dry <- c(predicted_segment_dry, speed_dry)
    predicted_segment_rain <- c(predicted_segment_rain, speed_rain)
    prediction_list[[i]] <- prediction_export
    # --- END ====== Build prediction_data ---
  }
  
  # combine all into one dataframe
  prediction_segments <- do.call(rbind, prediction_list)
  # store
  rvSegment$segment_dry <- mean(predicted_segment_dry)
  rvSegment$segment_rain <- mean(predicted_segment_rain)

  # return segments
  return(prediction_segments)
}

# Convert duration to hh:mm:ss format
format_duration <- function(seconds) {
  h <- floor(seconds / 3600)
  m <- floor((seconds %% 3600) / 60)
  s <- round(seconds %% 60)
  sprintf("%02d:%02d:%02d", h, m, s)
}

calculate_metrics_predict <- function(line_length_meters, all_predict_dry, all_predict_rain) {
 # take length in km
  total_length_km <- as.numeric(line_length_meters) / 1000
  # take speed
  predicted_speed_dry <- mean(all_predict_dry)
  predicted_speed_rain <- mean(all_predict_rain)

  # Compute predicted duration for given distance (in seconds)
  predicted_duration_sec_dray <- (total_length_km / predicted_speed_dry) * 3600
  predicted_duration_sec_rain <- (total_length_km / predicted_speed_rain) * 3600

  # from predict
  predicted_duration_hms_dray <- format_duration(predicted_duration_sec_dray)
  predicted_duration_hms_rain <- format_duration(predicted_duration_sec_rain)
  # return
  list(
    length_km = round(total_length_km, 2),
    dry_duration = predicted_duration_hms_dray,
    rain_duration = predicted_duration_hms_rain,
    dry_speed = round(predicted_speed_dry, 1),
    rain_speed = round(predicted_speed_rain, 1)
  )
}

clear_layers_on_map <- function(WhereIs){
  # clear map
  # leafletProxy("mapLalana") %>%
  #   clearMarkers() %>% for all marker
  #   removeShape("route_line")%>%
  #   removeShape("dis_boundaries")
  #   removeMarker(layerId = "marker5") for single marker

  # tazonina ny district fa tsy alana
  #ids_to_remove <- c()
  proxy <- leafletProxy("mapLalana") %>% clearMarkers()
  if (WhereIs == "marqueurs"){
    ds_to_remove <- c("route_line")
    # effacer
    for (id in ds_to_remove) {
      proxy <- proxy %>% removeShape(layerId = id)
    }
    proxy
  }
  if (WhereIs == "tous"){
    ds_to_remove <- c("route_line", "dis_boundaries")
    # effacer
    for (id in ds_to_remove) {
      proxy <- proxy %>% removeShape(layerId = id)
    }
    proxy
  }
}

filterLoc_load_on_map <- function(selected_id, df_markers, inWhere){
  # Check if df_locData is NULL or empty
  if (is.null(df_markers) || nrow(df_markers) == 0) return()

  # Filter
  filtered_data <- df_markers[df_markers$loc_code == selected_id, ]
  if (nrow(filtered_data) > 0) {
    loc_code <- filtered_data$loc_code
    loc <- filtered_data$loc
    lng <- filtered_data$lng
    lat <- filtered_data$lat
    
    # put the marker
    if (!is.null(inWhere) && inWhere == "depart"){
      # store for OSRM
      rv$pos_a <- c(lng, lat)
      rv$point_a <- loc
      # render on map
      addMarker_on_map(lng, lat, "marker_a", loc, iconA)
    }
    if (!is.null(inWhere) && inWhere == "arrive"){
      # store for OSRM
      rv$pos_b <- c(lng, lat)
      rv$point_b <- loc
      # render on map
      addMarker_on_map(lng, lat, "marker_b", loc, iconB)
    }
  }
}

filterFS_load_on_map <- function(selected_id, df_markers, inWhere){
  # Check if df_locData is NULL or empty
  if (is.null(df_markers) || nrow(df_markers) == 0) return()

  # Filter
  filtered_data <- df_markers[df_markers$fs_code == selected_id, ]
  if (nrow(filtered_data) > 0) {
    fs_code <- filtered_data$fs_code
    fs_nom <- filtered_data$fs_nom
    fs_type <- filtered_data$fs_type
    lng <- filtered_data$lng
    lat <- filtered_data$lat
    fsIcon <- if (fs_type == "CSB2") icon_CSB2 else icon_CSB1
    
    # put the marker
    if (!is.null(inWhere) && inWhere == "depart"){
      # store for OSRM
      rv$pos_a <- c(lng, lat)
      rv$point_a <- fs_nom
      rv$point_a_fs_type <-  fs_type
      # render on map
      addMarker_on_map(lng, lat, "marker_a", fs_nom, fsIcon)
    }
    if (!is.null(inWhere) && inWhere == "arrive"){
      # store for OSRM
      rv$pos_b <- c(lng, lat)
      rv$point_b <- fs_nom
      rv$point_b_fs_type <-  fs_type
      # render on map
      addMarker_on_map(lng, lat, "marker_b", fs_nom, fsIcon)
    }
  }
}

addMarker_on_map <- function(lng, lat, markerId, markerLabel, makerIcon){
  # render map
  leafletProxy("mapLalana") %>%
    removeMarker(layerId = markerId) %>%
    addMarkers(
      lng = lng, lat = lat, layerId = markerId, 
      icon = makerIcon,
      # popup = paste("Position A (Fokontany:", rv$point_a, ")"),
      label = markerLabel,
      labelOptions = labelOptions(
        noHide = TRUE,  
        offset = c(0, 5),
        direction = "auto",  # top, bottom
        textOnly = TRUE 
      )
    )
}

# --- =============== render ===================
# render filtre
output$blocFiltre <- renderUI({
  # miaraka @ langue
  # lang_val <- langue() 
  # menu_11_filter(lang_val)
  menu_11_filter
})

# render export
output$blocExport <- renderUI({
    menu_11_export
})

# render Leaflet 
output$mapLalana <- renderLeaflet({
  initLeaflet()
})

#------ =================== observ =======================
# Wait 1 second for map ready
observe({
  invalidateLater(1000, session)
  if (!map_ready()) {
      map_ready(TRUE)
  }
})

# Toggle visibility of dropdowns based on checkbox
observe({
  if (!is.null(input$marqueurs)) {
    if (input$marqueurs) {
      shinyjs::show("marker_group")
      shinyjs::hide("depart_group")
      shinyjs::hide("arrivee_group")
      # set input value

      # clearMap before
      clear_layers_on_map("marqueurs")
    } else {
      shinyjs::hide("marker_group")
      shinyjs::show("depart_group")
      shinyjs::show("arrivee_group")
    }
  }
})

# Toggle visibility of bloc_export fo fill the map
observeEvent(input$menu_11_map_export, {
  shinyjs::toggle("bloc_export")
  if(!route_value()){
    # shinyjs::show("infos_route_initial") 
    shinyjs::hide("infos_route_container") 
  }
  else{
    # shinyjs::hide("infos_route_initial") 
    shinyjs::show("infos_route_container") 
  }
})

# filter au niveau administratif
observeEvent(input$menu_11_dis, {
  selected_id <- input$menu_11_dis 

  # load feature; keep geojson not postgis via performance of the query
  setDis_renderToMap(selected_id, "mapLalana")
  output$mapLalana <- renderLeaflet({ initLeaflet() })  # Force re-render

  # get list for sub SelectInput
  result <- admToList("commune", selected_id)
  updateSelectInput(session, "menu_11_com_depart", choices = result, selected = "") # NULL
  updateSelectInput(session, "menu_11_com_arrive", choices = result, selected = "") # NULL
   
  # keep all formation sanitaire
  update_fs_list(7, selected_id, "nom_fs_depart", "menu_11")
  update_fs_list(7, selected_id, "nom_fs_arrive", "menu_11")
})

# filter au choix un point de départ
observeEvent(input$depart, {
  req(input$depart != "")  # only run logic when a real choice is made
  selected_id <- input$depart 
  # store for marker
  rv$point_a_choix = selected_id

  if (selected_id == "csb"){
    # commune, fs afficher
    shinyjs::show("menu_11_zone_com_depart")
    shinyjs::show("bloc-fs-depart")
    shinyjs::hide("menu_11_zone_fkt_depart")
    shinyjs::hide("menu_11_zone_loc_depart")
   
  } else {
     # commune fkt, loc afficher; 
    shinyjs::show("menu_11_zone_com_depart")
    shinyjs::show("menu_11_zone_fkt_depart")
    shinyjs::show("menu_11_zone_loc_depart")
    shinyjs::hide("bloc-fs-depart")
    # update loc label as site as village
    if (selected_id == "site"){
      site_label <- ifelse(langue() == "en", "Community site", "Site communautaire")
      updateSelectInput(session, "menu_11_loc_depart", site_label, choices = c(" " = ""), selected = "")  
    }
    if (selected_id == "village"){
      updateSelectInput(session, "menu_11_loc_depart", "Village", choices = c(" " = ""), selected = "")  
    }
  }
})

# filter au choix un point d'arrive
observeEvent(input$arrivee, {
  req(input$arrivee != "")  # only run logic when a real choice is made
  selected_id <- input$arrivee 
  # store for marker
  rv$point_b_choix = selected_id
  if (selected_id == "csb"){
    # commune, fs afficher
    shinyjs::show("menu_11_zone_com_arrive")
    shinyjs::show("bloc-fs-arrive")
    shinyjs::hide("menu_11_zone_fkt_arrive")
    shinyjs::hide("menu_11_zone_loc_arrive")
    
  } else{
    # commune fkt, loc afficher
    shinyjs::show("menu_11_zone_com_arrive")
    shinyjs::show("menu_11_zone_fkt_arrive")
    shinyjs::show("menu_11_zone_loc_arrive")
    shinyjs::hide("bloc-fs-arrive")
    # update loc label as site as village
    if (selected_id == "site"){
      site_label <- ifelse(langue() == "en", "Community site", "Site communautaire")
      updateSelectInput(session, "menu_11_loc_arrive", site_label, choices = c(" " = ""), selected = "")  
    }
    if (selected_id == "village"){
      updateSelectInput(session, "menu_11_loc_arrive", "Village", choices = c(" " = ""), selected = "")  
    }
  }
})

observeEvent(input$menu_11_com_depart, {
  selected_id <- input$menu_11_com_depart 
  result <- admToList("fokontany", selected_id)
  updateSelectInput(session, "menu_11_fkt_depart", choices = result, selected = "") # NULL
  # get list of fs for sub SelectInput
  update_fs_list(10, selected_id, "nom_fs_depart", "menu_11") 
})

observeEvent(input$menu_11_com_arrive, {
  selected_id <- input$menu_11_com_arrive 
  result <- admToList("fokontany", selected_id)
  updateSelectInput(session, "menu_11_fkt_arrive", choices = result, selected = "") # NULL
  # get list of fs for sub SelectInput
  update_fs_list(10, selected_id, "nom_fs_arrive", "menu_11") 
})

observeEvent(input$menu_11_fkt_depart, {
  selected_id <- input$menu_11_fkt_depart 
  selected_id_site_village <- input$depart 

  if (is.null(selected_id_site_village)) return()

  result <- admToList_site_village(selected_id, selected_id_site_village)
  rvMarkers$locData_depart <- result

  result_SelectInput <- c(" " = "", setNames(result$loc_code, result$loc))
  updateSelectInput(session, "menu_11_loc_depart", choices = result_SelectInput, selected = "") # NULL
  # get list of fs for sub SelectInput
  update_fs_list(13, selected_id, "nom_fs_depart", "menu_11") 
})

observeEvent(input$menu_11_fkt_arrive, {
  selected_id <- input$menu_11_fkt_arrive
  selected_id_site_village <- input$arrivee 

  if (is.null(selected_id_site_village)) return()

  result <- admToList_site_village(selected_id, selected_id_site_village)
  rvMarkers$locData_arrive <- result

  result_SelectInput <- c(" " = "", setNames(result$loc_code, result$loc))
  updateSelectInput(session, "menu_11_loc_arrive", choices = result_SelectInput, selected = "") # NULL
  # get list of fs for sub SelectInput
  update_fs_list(13, selected_id, "nom_fs_arrive", "menu_11") 
})

# si on veut afficher les fs du depart
observeEvent(input$fs_depart_on_map, {
  if (!is.null(rvMarkers$fsData_depart)) {
    showFsOnMap("mapLalana", "data_points_markers_depart", rvMarkers$fsData_depart)
  }
})

# si on veut afficher les fs d'arrivée
observeEvent(input$fs_arrive_on_map, {
  if (!is.null(rvMarkers$fsData_arrive)) {
    showFsOnMap("mapLalana", "data_points_markers_arrive", rvMarkers$fsData_arrive)
  }
})

# -- ======================= pour placer lng, lat on map
observeEvent(input$menu_11_loc_depart,{
  selected_id <- input$menu_11_loc_depart 
  if (!is.null(rvMarkers$locData_depart)) {
    filterLoc_load_on_map(selected_id, rvMarkers$locData_depart, "depart")
  }
})

observeEvent(input$menu_11_loc_arrive,{
  selected_id <- input$menu_11_loc_arrive 
  if (!is.null(rvMarkers$locData_arrive)) {
    filterLoc_load_on_map(selected_id, rvMarkers$locData_arrive, "arrive")
  }
})

# -- ======================= pour placer lng, lat hoan'ny FS on map
observeEvent(input$nom_fs_depart,{
  selected_id <- input$nom_fs_depart 
   if (!is.null(rvMarkers$fsData_depart)) {
    filterFS_load_on_map(selected_id, rvMarkers$fsData_depart, "depart")
  }
})

observeEvent(input$nom_fs_arrive,{
  selected_id <- input$nom_fs_arrive 
   if (!is.null(rvMarkers$fsData_arrive)) {
    filterFS_load_on_map(selected_id, rvMarkers$fsData_arrive, "arrive")
  }
})

# ---- ======================= events for mapClick ==========================
# Observe map clicks pour positionner point A, point B
observeEvent(input$mapLalana_click, {
  # -- only if marqueurs is checked
  if (isTRUE(input$marqueurs)){
    # check event click on map 
    click <- input$mapLalana_click
    lat <- click$lat
    lng <- click$lng
    # check if in fkt boundary to get information fkt
    clicked_fkt <- get_fokontany(lng, lat)

    # Convert click coordinates into an sf POINT
    click_point <- st_sfc(st_point(c(lng, lat)), crs = 4326)
    # Make sure CRS is aligned
    click_point <- st_transform(click_point, st_crs(polygons_sf))

    if (!is.null(polygons_sf) && inherits(polygons_sf, "sf") && nrow(polygons_sf) > 0) {
      # Option 1: Check if point is inside district choosen
      # inside <- st_within(click_point, polygons_sf, sparse = FALSE)[1, 1]
      # Option 2: use st_intersects (inside OR touching)
      # inside <- st_intersects(click_point, polygons_sf, sparse = FALSE)[1, 1]
      # Option 3: use st_contains (polygon contains point)
      # inside <- st_contains(polygons_sf, click_point, sparse = FALSE)[1, 1]

      inside <- any(st_within(click_point, polygons_sf, sparse = FALSE))
      if (inside) {
        # check click count
        if (rv$click_count == 0) {
          rv$pos_a <- c(lng, lat)
          rv$point_a <- clicked_fkt
          rv$click_count <- 1
          output$position_a <- renderText({
            paste0("point(", round(lng, 5), ", ", round(lat, 5), ") \nFokontany: ", rv$point_a)
          })
          # Show overflow-y-text-output
          shinyjs::show("bloc-position_a") 

          # render map
          addMarker_on_map(lng, lat, "marker_a", rv$point_a, iconA)

        } else if (rv$click_count == 1) {
          rv$pos_b <- c(lng, lat)
          rv$point_b <- clicked_fkt
          rv$click_count <- 2
          output$position_b <- renderText({
            paste0("point(", round(lng, 5), ", ", round(lat, 5), ") \nFokontany: ", rv$point_b)
          })
          # Show overflow-y-text-output
          shinyjs::show("bloc-position_b") 
          
          # render map
          addMarker_on_map(lng, lat, "marker_b", rv$point_b, iconB)
        }
      }
      else{
        # “default”, “message”, “warning”, “error”
        showNotification("Vous avez cliqué en dehors de la limite du district choisi.", type = "warning")
      }
    }
    else{
        # “default”, “message”, “warning”, “error”
        showNotification("Veuillez choisir un district", type = "warning")
    }
  }
  else{
    # “default”, “message”, “warning”, “error”
    showNotification("Activer marquers si vous voulez cliquer directement sur la carte", type = "message")
  }
})
  
# Observe remove_pt_a button click
observeEvent(input$remove_pt_a, {
  leafletProxy("mapLalana") %>%
    removeMarker(layerId = "marker_a")
  rv$pos_a <- NULL
  rv$point_a <- NULL
  output$position_a <- renderText("")
  output$infos_route <- renderUI({})
  
  if (!is.null(rv$pos_b)) {
    rv$click_count <- 1 
  } else {
    rv$click_count <- 0
  }
})
  
# Observe remove_pt_b button click
observeEvent(input$remove_pt_b, {
  leafletProxy("mapLalana") %>%
    removeMarker(layerId = "marker_b")
  rv$pos_b <- NULL
  rv$point_b <- NULL
  if (!is.null(rv$pos_a)) {
    rv$click_count <- 1
  } else {
    rv$click_count <- 0
  }
  output$position_b <- renderText("")
  output$infos_route <- renderUI({})
})

# Observe map_clear button click
observeEvent(input$menu_11_map_clear, {
  # clear map
  clear_layers_on_map("tous")
  
  # set inital value
  rv$click_count <- 0
  rv$pos_a <- NULL
  rv$pos_b <- NULL
  rv$point_a <- NULL
  rv$point_b <- NULL
  rv$point_a_choix <- NULL
  rv$point_b_choix <- NULL
  rv$point_a_fs_type <- NULL
  rv$point_b_fs_type <- NULL

  rv$route_polyline <- NULL
  rv$limite_polygon = NULL
  rv$route_data_for_export = NULL 
  rv$route_data_for_html = NULL 
  rv$dis_xmin = NULL
  rv$dis_ymin = NULL
  rv$dis_xmax = NULL
  rv$dis_ymax = NULL

  rv$rt_xmin = NULL
  rv$rt_ymin = NULL
  rv$rt_xmax = NULL
  rv$rt_ymax = NULL

  output$position_a <- renderText("")
  output$position_b <- renderText("")
  output$infos_route <- renderUI({})

  # hide all infos
  shinyjs::hide("bloc-position_a") 
  shinyjs::hide("bloc-position_b") 
  shinyjs::hide("infos_route_container") 
  # shinyjs::show("infos_route_initial") 
  shinyjs::hide("bloc_export") 


  # render_clear_all
  updateSelectInput(session, "menu_11_dis", selected = "") 
  updateSelectInput(session, "depart", selected = "") 
  updateSelectInput(session, "menu_11_com_depart", choices = c(" " = ""), selected = "") 
  updateSelectInput(session, "menu_11_fkt_depart", choices = c(" " = ""), selected = "")  
  updateSelectInput(session, "menu_11_loc_depart", choices = c(" " = ""), selected = "") 
  updateSelectInput(session, "nom_fs_depart", selected = "")  

  updateSelectInput(session, "arrivee", selected = "") 
  updateSelectInput(session, "menu_11_com_arrive", choices = c(" " = ""), selected = "") 
  updateSelectInput(session, "menu_11_fkt_arrive", choices = c(" " = ""), selected = "")  
  updateSelectInput(session, "menu_11_loc_arrive", choices = c(" " = ""), selected = "") 
  updateSelectInput(session, "nom_fs_arrive", selected = "")  

  shinyjs::hide("menu_11_zone_com_depart") 
  shinyjs::hide("menu_11_zone_fkt_depart") 
  shinyjs::hide("menu_11_zone_loc_depart") 
  shinyjs::hide("bloc-fs-depart")
 
  
  shinyjs::hide("menu_11_zone_com_arrive") 
  shinyjs::hide("menu_11_zone_fkt_arrive") 
  shinyjs::hide("menu_11_zone_loc_arrive") 
  shinyjs::hide("bloc-fs-arrive")
 
})

# Observe map_trace by pos_a, pos_b (via map click or administrif)
observeEvent(input$menu_11_map_trace, {
  district_id <- input$menu_11_dis 
  coords <- paste0(rv$pos_a[1], ",", rv$pos_a[2], ";", rv$pos_b[1], ",", rv$pos_b[2])
  api_call <- paste0(osrm_url, coords, osrm_args)
  response <- GET(api_call)
  content <- content(response, "text", encoding = "UTF-8")
  data <- fromJSON(content)
  # if 200
  if (data$code == "Ok"){
    route_coords <- data$routes$geometry$coordinates[[1]]
    duration_seconds <- data$routes$duration
    distance_meters <- data$routes$distance
    distance_km <- round(distance_meters / 1000, 2)
    # convert to wkt this linestring
    route_wkt <- convert_to_linestring(route_coords)
    
    # Ensure it's a matrix
    if (is.list(route_coords)) {
      coords_mat <- do.call(rbind, route_coords)
    } else {
      coords_mat <- route_coords
    }

    # Calculate bounds
    rv$rt_xmin <- min(coords_mat[,1])
    rv$rt_xmax <- max(coords_mat[,1])
    rv$rt_ymin <- min(coords_mat[,2])
    rv$rt_ymax <- max(coords_mat[,2])

    # --- ============================  SHOW ROAD ON MAP ---
    if(!is.null(route_coords)) {
      # Show infos_route container before tracing
      route_value(TRUE)
      # prepare polyline
      route_coords_leaflet <- route_coords[, c(2, 1)]
      rv$route_polyline <- as.data.frame(route_coords_leaflet)
      colnames(rv$route_polyline) <- c("latitude", "longitude")
      leafletProxy("mapLalana") %>%
        removeShape("route_line") %>%
        addPolylines(data = rv$route_polyline,
              lat = ~latitude,
              lng = ~longitude,
              color = "#1a5fb4", weight = 5, opacity = 0.8, layerId = "route_line")

    }else{
      # hide
      route_value(FALSE)
    }

    # -- ============================ prepare GAM Model Prediction
    id_notification <- showNotification("Processing route... This may take a moment...", duration = NULL, type = "message", closeButton = FALSE)
    on.exit(removeNotification(id_notification), add = TRUE)
    
    conn <- NULL # Initialize conn to NULL for finally block
    # ---- ============ BEGIN of progress
    withProgress(message = 'Calculating Route Data', detail = 'Starting...', value = 0, {
       tryCatch({
        # -- cnx
          conn <- dbConnect(
            RPostgres::Postgres(),
            host = db_config$host,
            port = db_config$port,
            dbname = db_config$dbname,
            user = db_config$user,
            password = db_config$password
          )
          incProgress(0.1, detail = "Preparing route data...")
          # get query intesects to list occupation du sol
          # -- ============================ prepare GAM Model Prediction
          coords_str <- gsub("LINESTRING\\(|\\)", "", route_wkt)
          coord_pairs <- strsplit(coords_str, ", ")[[1]]
          route_coords <- do.call(rbind, lapply(coord_pairs, function(x) as.numeric(strsplit(x, " ")[[1]])))
          route_line <- st_sfc(st_linestring(route_coords), crs = 4326)
          route_line <- st_transform(route_line, 32738) # EPSG:32738 = WGS84 / UTM zone 38S
          line_length_meters <- as.numeric(st_length(route_line)) # ou bien distance_meters
          
          incProgress(0.2, detail = "Generating segments...")
          # mahazo  segment_id, segment_wkt, geom, bbox --from sql_intersects.R
          sqlSegments <- sql_with_segments(route_wkt)
          sf_segments <- st_read(conn, query = sqlSegments, quiet = TRUE)
          num_segments <- nrow(sf_segments)

          # raisina ny valeur ny vitesse
          speed_choice <- input$vitesse
          prediction_export_list <- list() 
          all_predict_dry <- c()
          all_predict_rain <- c()
        
          # -- loop each segment
          if (num_segments > 0) {
            for (i in 1:num_segments) {
              nom_track  <- paste0("track_", i)
              incProgress(0.7 / num_segments,
                          message = glue("Processing segment {i} of {num_segments}..."),
                          detail = glue("BBox {round(sf_segments$bbox_xmin[i], 4)}, {round(sf_segments$bbox_ymin[i], 4)}"))
              
              # call progress_segment for prepare duration
              rvSegment <- reactiveValues(
                segment_dry = NULL,
                segment_rain = NULL
              )
              # mila diovina ny landcover
              # Eto, dia natokana aloha ny an'i IFANADIANA MAKA LAY landcover taloha
              res <- process_segment_predict(district_id, rvSegment, nom_track, line_length_meters, speed_choice, sf_segments$segment_wkt[i], sf_segments$bbox_xmin[i], sf_segments$bbox_xmax[i],
                                    sf_segments$bbox_ymin[i], sf_segments$bbox_ymax[i], conn)

              # store
              prediction_export_list[[i]] <- res # prediction_segments
              all_predict_dry  <- c(all_predict_dry, as.numeric(rvSegment$segment_dry)) 
              all_predict_rain <- c(all_predict_rain, as.numeric(rvSegment$segment_rain)) 
            }
          }
  
          incProgress(0.95, detail = "Finalizing metrics...")
          # call metrics for final calculate
          metrics <- calculate_metrics_predict(line_length_meters, all_predict_dry, all_predict_rain)
          showNotification("Route analysis complete!", type = "message", duration = 5)

          # --- POPULATE REACTIVE VALUE FOR EXPORT ---
          # for ========================== build DT tabl
          # combine all into one dataframe
          prediction_export_segments <- do.call(rbind, prediction_export_list)
          rv$route_data_for_html <- prediction_export_segments

          # req(metrics)
          rv$route_data_for_export <- list(
            point_a = rv$point_a_choix,
            point_b = rv$point_b_choix,
            point_a_fs_type = rv$point_a_fs_type,
            point_b_fs_type = rv$point_b_fs_type,
            start_lng = round(rv$pos_a[1], 5),
            start_lat = round(rv$pos_a[2], 5),
            start_fkt = rv$point_a,
            end_lng = round(rv$pos_b[1], 5),
            end_lat = round(rv$pos_b[2], 5),
            end_fkt = rv$point_b,
            distance_km = distance_km,
            duree_dray = metrics$dry_duration,
            duree_rain = metrics$rain_duration,
            vitesse_dray = paste0(metrics$dry_speed, "km/h"),
            vitesse_rain = paste0(metrics$rain_speed, "km/h")
          )
          # -- ============================ END OF prepare GAM Model Prediction
         
          # -- ============================ prepare infos 
          output$infos_route <- renderUI({
            HTML(paste0(buildTabletoExport_Summary()))
          })
        
        }, error = function(e) {
          showNotification(paste("error ", e$message), type = "error", duration = NULL)
          warning("Erreur de chargement:", e$message)
        }, finally = {
          if (!is.null(conn)) {
            dbDisconnect(conn)
          }
      })
      # terminate progress
      incProgress(1.0, detail = "Done.")
    }) # ---- ============ END of progress
    # -- ============================ END OF prepare GAM Model Prediction
  }
  else {
    showNotification("Could not trace route. Ensure locations are valid", type = "error")
    output$infos_route <- renderUI({ # Clear info or show error message
      HTML("Could not trace route.")
    })
  }
})

# -- ============================= To build export ================
buildTabletoExport_Details <- function(){
  # track = track,
  # occupation = x_nature,
  # distance = round(x_length, 2),
  # pente = slope_factor,
  # elevation = elev_segment,
  # individual = individual,
  # speed_rain = speed_rain,
  # speed_dry  = speed_dry,
  # duree_rain = duree_segement_hms_rain,
  # duree_dry  = duree_segement_hms_dray

  data_df <- rv$route_data_for_html
  data_df <- data_df %>%
    # arrange(track) %>%
    select(track, occupation, distance) 

  html_table_string_all <- "<table style='width:100%; border-collapse: collapse;'>
    <thead>
      <tr style='background-color:#f2f2f2;'>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>track</th>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>occupation</th>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>distance (m)</th>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>pente</th>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>elevation</th>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>individual</th>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>vit. pluie (km/h)</th>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>vitesse (km/h)</th>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>duree_pluie</th>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>duree</th>
      </tr>
    </thead>
    <tbody>"
  html_table_string <- "<table style='width:100%; border-collapse: collapse;'>
    <thead>
      <tr style='background-color:#f2f2f2;'>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>track</th>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>occupation</th>
        <th style='padding: 8px; border: 1px solid #ddd; text-align: left;'>distance (m)</th>
      </tr>
    </thead>
    <tbody>"
  # -- Loop through the data frame
  # -- order_field, nature, length_meters
  for (i in 1:nrow(data_df)) {
    current_id <- data_df$track[i]
    current_occupation <- data_df$occupation[i]
    current_metre <- round(as.numeric(data_df$distance[i]), 3)
    current_pente<- round(as.numeric(data_df$pente[i]), 3)
    current_elevation <- round(as.numeric(data_df$elevation[i]), 3)
    current_individual <- data_df$individual[i]
    current_speed_rain <- round(as.numeric(data_df$speed_rain[i]), 2)
    current_speed_dry <- round(as.numeric(data_df$speed_dry[i]), 2)
    current_duree_rain <- data_df$duree_rain[i]
    current_duree_dry <- data_df$duree_dry[i]

    html_table_string_all <- paste0(
      html_table_string,
      "<tr style='background-color:", ifelse(i %% 2 == 0, "#ffffff", "#f9f9f9"), ";'>", # Alternating row colors
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_id, "</td>",
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_occupation, "</td>",
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_metre, "</td>",
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_pente, "</td>",
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_elevation, "</td>",
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_individual, "</td>",
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_speed_rain, "</td>",
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_speed_dry, "</td>",
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_duree_rain, "</td>",
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_duree_dry, "</td>",
      "</tr>\n"
    )

    html_table_string <- paste0(
      html_table_string,
      "<tr style='background-color:", ifelse(i %% 2 == 0, "#ffffff", "#f9f9f9"), ";'>", # Alternating row colors
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_id, "</td>",
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_occupation, "</td>",
      "<td style='padding: 8px; border: 1px solid #ddd; text-align: left;'>", current_metre, "</td>",
      "</tr>\n"
    )
  }

  # 4. Close the table body and table tags
  html_table_string <- paste0(html_table_string, "  </tbody>\n</table>")
  return(as.character(html_table_string))
}

buildTabletoExport_Summary <- function(){
  xval <- rv$route_data_for_export
  point_a <- xval$point_a
  point_b <- xval$point_b
  point_a_fs_type <- xval$point_a_fs_type
  point_b_fs_type <- xval$point_b_fs_type

  img_depart <- NULL 
  img_arrive <- NULL 
  loc_depart <- NULL 
  loc_arrive <- NULL 
  
  if (!is.null(point_a) && point_a == "csb"){
    loc_depart  <- "FS"
    if (point_a_fs_type == "CSB2"){
      img_depart <- base64enc::dataURI(file = "www/img/icons/red-plus.png", mime = "image/png")
    }
    else{
      img_depart <- base64enc::dataURI(file = "www/img/icons/blue-plus.png", mime = "image/png")
    }
  } else{
    loc_depart  <- "Marker A"
    img_depart <- base64enc::dataURI(file = "www/img/icons/marker-icon-green.png", mime = "image/png")
  }
  
  if (!is.null(point_b) && point_b == "csb"){
    loc_arrive  <- "FS"
    if (point_b_fs_type == "CSB2"){
      img_arrive <- base64enc::dataURI(file = "www/img/icons/red-plus.png", mime = "image/png")
    }
    else{
      img_arrive <- base64enc::dataURI(file = "www/img/icons/blue-plus.png", mime = "image/png")
    }
  } else {
    loc_arrive <- "Marker B"
    img_arrive <- base64enc::dataURI(file = "www/img/icons/marker-icon-red.png", mime = "image/png")
  }
  
  htmlContents <- glue('
    <table id="Matable" style="width: 100%; height:auto;border:1px #77767b;" border="1">
      <tbody>
        <tr style="height: 18px; background-color: #3C8DBC; color:#e1f5f5; text-align: center; font-weight: bold;">
          <td>Départ</td>
          <td>Arrivée</td>
          <td>Distance</td>
          <td>Durée sans pluie</td>
          <td>Durée avec pluie</td>
          <td>Infos client</td>
        </tr>
        <tr style="text-align: left; padding-left: 1px; font-family: Calibri, Arial;">
          <td style="text-align: center;" alt="Position: départ" >
            <img src="{img_depart}" style ="width:25px; height:25px;" />
            <small>point ({xval$start_lng}, {xval$start_lat})</small><br/>
            ({loc_depart}: {xval$start_fkt})
          </td>
          <td style="text-align: center;" alt="Position: arrivée" >
            <img src="{img_arrive}" style ="width:25px; height:25px;" />
            <small>point ({xval$end_lng}, {xval$end_lat})</small><br/>
            ({loc_arrive}: {xval$end_fkt})
          </td>
          <td style="text-align: center;">{xval$distance_km} km</td>
          <td>{xval$duree_dray}<br/>
            <small>( {xval$vitesse_dray})</small>
          </td>
          <td>{xval$duree_rain}<br/>
            <small>( {xval$vitesse_rain})</small>
          </td>
          <td>
            Connecté le {rvUser$connection_time}<br/>
            <small>(adresse IP: {rvUser$user_ip})</small>
          </td>
        </tr>
      </tbody>
    </table>
  ')
  return(as.character(htmlContents))
}

buildExportDataMap <- function(img_file) {
  # get the titre of menu
  #titrePage <- shinyjs::runjs("document.getElementById('submenu_11').getAttribute('data-label');")

  table_contents <- buildTabletoExport_Summary()
  table_contents_Details <- buildTabletoExport_Details()
  
  author <- "Pivot"  # author name here
  date_export <- format(Sys.Date(), "%d %B %Y")
  # Embed CSS
  css_code <- paste(readLines("www/css/export_menu_11.css", warn = FALSE), collapse = "\n")
  img_base64 <- base64enc::dataURI(file = img_file, mime = "image/png")
     
  # build html
  html <- glue('
  <html>
    <head>
      <meta charset="UTF-8">
      <style>
      {css_code}
      </style>
    </head>
    <body>
      <h1>LALANA - Estimation itinéraires</h1>

      <div class="map-container">
        <img src="{img_base64}" alt="Carte Leaflet" />
      </div>
      
      <hr>
      
      {table_contents}
      
      <hr>
      {table_contents_Details}

      <div class="footer">
        Auteur: {author} | Date: {date_export}
      </div>
    </body>
  </html>
  ')

  return(as.character(html))
}

buildExportDataOnly <- function() {
  table_contents <- buildTabletoExport_Summary()
  table_contents_Details <- buildTabletoExport_Details()
  
  author <- "Pivot"  # author name here
  date_export <- format(Sys.Date(), "%d %B %Y")
  # Embed CSS
  css_code <- paste(readLines("www/css/export_menu_11.css", warn = FALSE), collapse = "\n")
    
  # build html
  html <- glue('
  <html>
    <head>
      <meta charset="UTF-8">
      <style>
      {css_code}
      </style>
    </head>
    <body>
      <h1>LALANA - Estimation itinéraires</h1>
      {table_contents}
      <hr>
      {table_contents_Details}

      <div class="footer">
        Auteur: {author} | Date: {date_export}
      </div>
    </body>
  </html>
  ')

  return(as.character(html))
}

# -- ========== export
output_ready <- reactive({
  x <- rv$route_data_for_export
  # Check that required fields are present and not null or NA
  !is.null(x$start_lng) && !is.na(x$start_lng) &&
  !is.null(x$end_lng) && !is.na(x$end_lng) &&
  !is.null(x$start_fkt) && !is.na(x$start_fkt) &&
  !is.null(x$end_fkt) && !is.na(x$end_fkt)
})

# -- ========== full export (with map or only table)
output$downloadReport <- downloadHandler(
  filename = function() {
    ext <- switch(input$export_format,
                  html = ".html",
                  pdf = ".pdf",
                  docx = ".docx")  
    paste0("itineraire_", Sys.Date(), ext)
  },
  content = function(file) {
    if (!output_ready()) {
      showNotification("Les données ne sont pas encore prêtes pour l'export.", type = "error")
      return(NULL)
    }
    # Show spinner while exporting
    show_modal_spinner(text = "Exporter, veuillez patienter...")
    on.exit(remove_modal_spinner())

    # Build map to export
    if (isTRUE(input$downloadMap)){
      
      # --- Calculate bounding box from route_polyline
      if (!is.null(rv$route_polyline) && nrow(rv$route_polyline) > 0) {
        lngs <- rv$route_polyline$longitude
        lats <- rv$route_polyline$latitude
        # get its bounds
        xmin = min(lngs, na.rm = TRUE)
        xmax = max(lngs, na.rm = TRUE)
        ymin = min(lats, na.rm = TRUE)
        ymax = max(lats, na.rm = TRUE)

        # to over pproximate degree offset
        # 1 km ≈ 0.009 degrees
        # 5 km ≈ 0.045 degrees
        # 3 km ≈ 0.027 degrees
        buffer_deg <- 0.009

        # Apply buffer inward
        adj_xmin <- xmin - buffer_deg
        adj_ymin <- ymin - buffer_deg
        adj_xmax <- xmax + buffer_deg
        adj_ymax <- ymax + buffer_deg

        # fit-o @zay bounds-ny
        bounds <- list( xmin = adj_xmin, xmax = adj_xmax, ymin = adj_ymin, ymax = adj_ymax )
      } else {
        # fallback
        bounds <- list( xmin = rv$dis_xmin, xmax = rv$dis_xmax, ymin = rv$dis_ymin, ymax = rv$dis_ymax )
      }

      # ========== prepare icon for export
        point_a <- rv$point_a_choix
        point_b <- rv$point_b_choix
        point_a_fs_type <- rv$point_a_fs_type
        point_b_fs_type <- rv$point_b_fs_type
        img_depart <- NULL 
        img_arrive <- NULL 
       
        if (!is.null(point_a) && point_a == "csb"){
         if (point_a_fs_type == "CSB2"){
            img_depart <- makeBase64Icon("www/img/icons/red-plus.png")
          }
          else{
            img_depart <-makeBase64Icon("www/img/icons/blue-plus.png")
          }
        }else{
          img_depart <- makeBase64Icon("www/img/icons/marker-icon-green.png")
        }
        
        if (!is.null(point_b) && point_b == "csb"){
          if (point_b_fs_type == "CSB2"){
            img_arrive <- makeBase64Icon("www/img/icons/red-plus.png")
          }
          else{
            img_arrive <- makeBase64Icon("www/img/icons/blue-plus.png")
          }
        }else{
         img_arrive <- makeBase64Icon("www/img/icons/marker-icon-red.png")
        }
       # ========== END prepare icon for export
    
      # set map
      # addTiles("OpenStreetMap (OSM)") %>%
      map_to_export <- leaflet() %>%
        addTiles() %>%
        addScaleBar(position = "bottomleft") %>%
        { if (!is.null(rv$limite_polygon)) addPolygons(., data = rv$limite_polygon, fillColor = "transparent", color = "red", weight = 1, opacity = 1, fillOpacity = 0) else . } %>%
        { if (!is.null(rv$route_polyline)) addPolylines(., data = rv$route_polyline, lat = ~latitude, lng = ~longitude, color = "#3C8DBC", weight = 5, opacity = 0.8) else . } %>%
        { if (!is.null(rv$pos_a)) addMarkers(., lng = rv$pos_a[1], lat = rv$pos_a[2], icon = img_depart, label = "Départ") else .} %>%
        { if (!is.null(rv$pos_b)) addMarkers(., lng = rv$pos_b[1], lat = rv$pos_b[2], icon = img_arrive, label = "Arrivée",) else .} %>%
        fitBounds(bounds$xmin, bounds$ymin, bounds$xmax, bounds$ymax) %>%
        setMaxBounds(bounds$xmin, bounds$ymin, bounds$xmax, bounds$ymax)
     
      # Save map to HTML
      tmp_map <- tempfile(fileext = ".html")
      saveWidget(map_to_export, file = tmp_map, selfcontained = TRUE)

      # Capture map as PNG
      img_file <- tempfile(fileext = ".png")
      webshot2::webshot(tmp_map, file = img_file, zoom = 2)

      # Prepare embedded HTML with image and route details
      html <- buildExportDataMap(img_file)  
      tmp_html <- tempfile(fileext = ".html")
      writeLines(html, tmp_html)

      # Export according to selected format
      if (input$export_format == "html") {
        file.copy(tmp_html, file, overwrite = TRUE)

      } else if (input$export_format == "pdf") {
        webshot2::webshot(tmp_html, file = file, zoom = 2)

      } else if (input$export_format == "docx") {
        file.copy(tmp_html, file, overwrite = TRUE)
      }
    }
    else{ # -- only the table
      html <- buildExportDataOnly()  
      tmp_html <- tempfile(fileext = ".html")
      writeLines(html, tmp_html)

      if (input$export_format == "html") {
        file.copy(tmp_html, file)
      } else if (input$export_format == "pdf") {
        webshot2::webshot(tmp_html, file = file, zoom = 2)
      } else if (input$export_format == "docx") {
        # DOC can be simple HTML file with .doc extension
        file.copy(tmp_html, file)
      }
    }

  }
)



