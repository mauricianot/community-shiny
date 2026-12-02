# ----================== variables =============
mapOptimisation_ready <- reactiveVal(FALSE) 

rv_menu31 <- reactiveValues(
  dis_code = NULL,
  com = "NONE",
  fkt = "NONE",
  data_point_to_export = NULL,
  data_routes_current = NULL,
  data_routes_optimales = NULL,
  data_routes_second = NULL,
  zip_path = NULL
)

colors <- c("#233444", "#FC4F1E", "#92CB53")
date_tag <- format(Sys.Date(), "%Y%m%d")

render_clear_all_menu31 <- function(){
  # remove store
  rv_menu31$dis_code = NULL
  rv_menu31$com = "NONE"
  rv_menu31$fkt = "NONE"
  rv_menu31$data_point_to_export = NULL
  rv_menu31$data_routes_current = NULL
  rv_menu31$data_routes_optimales = NULL
  rv_menu31$data_routes_second = NULL

  # clear all choices
  updateSelectInput(session, "menu_31_dis", selected = "") 
  updateSelectInput(session, "menu_31_com", choices = c(" " = ""), selected = "") 
  updateSelectInput(session, "menu_31_fkt", choices = c(" " = ""), selected = "") 

  # clear map
  leafletProxy("mapOptimisation") %>% 
    clearMarkers() %>% 
    clearGroup("com_optimisation") %>% 
    clearGroup("fkt_optimisation") %>% 
    clearGroup("Routes Actuelles") %>%
    clearGroup("Routes Optimales") %>%
    clearGroup("Routes Deuxiemes")

  # Force re-render
  output$mapOptimisation <- renderLeaflet({ initLeaflet() })  
}

get_its_bounds <- function(selected_admin){
  # Get the bounding box of the selected feature
  bbox <- st_bbox(selected_admin)
  # Convert bounding box to numeric values
  f_xmin <- as.numeric(bbox["xmin"])
  f_ymin <- as.numeric(bbox["ymin"])
  f_xmax <- as.numeric(bbox["xmax"])
  f_ymax <- as.numeric(bbox["ymax"])
  # to reduice pproximate degree offset
  buffer_deg <- 0.027

  # Apply buffer inward
  xmin <- f_xmin + buffer_deg
  ymin <- f_ymin + buffer_deg
  xmax <- f_xmax - buffer_deg
  ymax <- f_ymax - buffer_deg

  adminBounds <- list(
    a_xmin = xmin,
    a_ymin = ymin,  
    a_xmax = xmax,
    a_ymax = ymax
  )
  
  return(adminBounds)
}

setComFkt_renderToMap <- function(selected_id){
  # clear all before
  leafletProxy("mapOptimisation") %>%
    clearMarkers() %>% 
    clearGroup("com_optimisation") %>%
    clearGroup("fkt_optimisation") 
  
  # commune
  queryComToMap <- sql_load_com_on_map(selected_id)
  sfCOM_toMap <- st_read(con, query = queryComToMap) 
  for(i in 1:nrow(sfCOM_toMap)) {
    polygon <- sfCOM_toMap[i, ]
    leafletProxy("mapOptimisation") %>%
      addPolygons(
        layerId = paste("plg_com_", polygon$id),
        data = polygon,
        color = "#46114d",
        fillColor = "transparent",   
        weight = 2,
        opacity = 0.8,
        fillOpacity = 0.1,
        group = "com_optimisation"
      )
  }

  # fokontany
  queryFktToMap <- sql_load_fkt_on_map(selected_id)
  sfFKT_toMap <- st_read(con, query = queryFktToMap) 
  # sfFKT_toMap <- fokontany_sf() %>%
  #   filter(grepl(selected_id, fkt_code, ignore.case = TRUE))
  
  for(i in 1:nrow(sfFKT_toMap)) {
    polygon <- sfFKT_toMap[i, ]
    leafletProxy("mapOptimisation") %>%
      addPolygons(
        layerId = paste("plg_fkt_", polygon$id),
        data = polygon,
        color = "#46114d",
        fillColor = "transparent",   
        weight = 0.5,
        opacity = 0.8,
        fillOpacity = 0.1,
        group = "fkt_optimisation"
      )
  }

  # add points & legend
  querySites <- ifelse(selected_id == "MG23206", sql_site_ifnd(), sql_site_mnj_nv(selected_id))
  labelSites  <- ifelse(selected_id == "MG23206", c("Site Actuelle","Site Unique Optimal","Deuxième Site Optimal"), c("1er choix","2e choix","3e choix"))
  sites <- dbGetQuery(con, querySites)
  # store
  rv_menu31$data_point_to_export <- sites 
  # load on map
  leafletProxy("mapOptimisation") %>%
   addCircles(
    data = sites,
    lng = ~lon,
    lat = ~lat,
    color = ~color,
    opacity = 1,
    weight = 7,
    #group = ~comm_fkt,
    popup = ~paste("<b>FS Name:</b>", comm_fkt,  "<br><b>Type:</b>", site_type),
    group = "pointGroup" 
  ) %>%
  addLegend("bottomleft",
    colors = colors,
    # labels = c("Site Actuelle","Site Unique Optimal","Deuxième Site Optimal"),
    labels = c("1er choix","2e choix","3e choix"),
    title = "Localisation site",  opacity = 1
  ) 
}

# flyTo Com dia aseho koa ny nom commune
flyToCom_renderToMap <- function(selected_id){
  #query
  req(selected_id)
  # commune
  queryComToMap <- sql_load_com_on_map(selected_id)
  selected_commune <- st_read(con, query = queryComToMap)
  if (nrow(selected_commune) > 0) {
    com_code_value <- selected_commune$com_code
    com_value <-  toupper(selected_commune$com)
    bCom <- get_its_bounds(selected_commune)

    # add label
    label_id <- paste0("com_", com_code_value) 
    leafletProxy("mapOptimisation") %>%
      removeMarker(layerId = label_id) %>%
      addLabelOnlyMarkers(
        lng = mean(c(bCom$a_xmin, bCom$a_xmax)), 
        lat = mean(c(bCom$a_ymin, bCom$a_ymax)),
        label = com_value,
        labelOptions = labelOptions(noHide = TRUE, direction = "center", offset = c(0, 0)),
        layerId = label_id 
      ) %>% 
      fitBounds(bCom$a_xmin, bCom$a_ymin, bCom$a_xmax, bCom$a_ymax)
  }
}

flyToFkt_renderToMap  <- function(selected_id){
  # filter limite fkt
  # selected_fokontany <- fokontany_sf() %>% filter(fkt_code == selected_id)

  queryFktToMap <- sql_load_fkt_on_map(selected_id)
  selected_fokontany <- st_read(con, query = queryFktToMap) 
    
  if (nrow(selected_fokontany) > 0) {
    fkt_code_value <- selected_fokontany$fkt_code
    fkt_value <-  toupper(selected_fokontany$fkt)
    bFkt <- get_its_bounds(selected_fokontany)

    # fly to the selected feature's bounds
    proxy <- leafletProxy("mapOptimisation") %>% fitBounds(bFkt$a_xmin, bFkt$a_ymin, bFkt$a_xmax, bFkt$a_ymax)

    # look at if ifanadiana, add Routes
    if(rv_menu31$dis_code == "MG23206") {
      # Get the routes
      # Split the string at the underscore
      # split_string <- strsplit(comm_fkt, "_")[[1]]
      # print(split_string[1], split_string[2])

      queryRoute_actuelles <- sql_route_current(fkt_value)
      routes_actuelles <- st_read(con, query = queryRoute_actuelles) 
      rv_menu31$data_routes_current <- routes_actuelles

      queryRoute_optimales <- sql_route_optimal(fkt_value)
      routes_optimales <- st_read(con, query = queryRoute_optimales)
      rv_menu31$data_routes_optimales <- routes_optimales

      queryRoute_deuxieme <- sql_route_second(fkt_value)
      routes_deuxiemes <- st_read(con, query = queryRoute_deuxieme)
      rv_menu31$data_routes_second <- routes_deuxiemes

      # atao ambony ny site-ny
      querySite_above <-  sql_site_ifnd_above(fkt_value)
      sites_ifnd <- dbGetQuery(con, querySite_above)
      
      # remove routes, point taloha
      proxy <- proxy %>% clearGroup("Routes Actuelles") %>%
        clearGroup("Routes Optimales") %>%
        clearGroup("Routes Deuxiemes") %>%
        clearGroup("pointGroup_ifnd") 

      # add routes 
      proxy <- proxy %>% addPolylines(data = routes_actuelles, group = "Routes Actuelles", color = "#233444", weight = 3)
      proxy <- proxy %>% addPolylines(data = routes_optimales, group = "Routes Optimales", color = "#FC4F1E", weight = 3)
      proxy <- proxy %>% addPolylines(data = routes_deuxiemes, group = "Routes Deuxiemes", color = "#92CB53", weight = 3)
      proxy <- proxy %>% addCircles( data = sites_ifnd, lng = ~lon, lat = ~lat, group = "pointGroup_ifnd", color = ~color, opacity = 1, weight = 7)
      proxy <- proxy %>% 
        addLayersControl(
          baseGroups = c("OpenStreetMap (OSM)","Satellite"),
          overlayGroups = c("Routes Actuelles", "Routes Optimales", "Routes Deuxiemes"),
          options = layersControlOptions(collapsed = FALSE)
        ) %>%
        hideGroup("Routes Actuelles") %>%
        hideGroup("Routes Optimales") %>%
        hideGroup("Routes Deuxiemes") 
        # Bring the Point Group (circles) to the front
        # oveLayerAbove("pointGroup", "Routes Actuelles")
    }
    proxy 
  }

}

# render filtre
output$blocFiltre_menu_31 <- renderUI({
  menu_31_filter
})

# render Leaflet 
output$mapOptimisation <- renderLeaflet({
  initLeaflet()
})

# Wait 1 second for map ready
observe({
  invalidateLater(1000, session)
  if (!mapOptimisation_ready()) {
      mapOptimisation_ready(TRUE)
  }
})

observe({
  shinyjs::disable("download_data_zip")  # Disable on app start
})
# ============ filter au niveau administratif
observeEvent(input$menu_31_dis, {
  req(input$menu_31_dis)
  selected_id <- input$menu_31_dis 
  rv_menu31$dis_code <- input$menu_31_dis 

  setDis_renderToMap(selected_id, "mapOptimisation")
  # Force re-render
  output$mapOptimisation <- renderLeaflet({  initLeaflet() }) 

  # clear all input
  # render_clear_all_menu31()

  # get list for sub SelectInput
  result <- admToList("commune", selected_id)
  updateSelectInput(session, "menu_31_com", choices = result, selected = "") # NULL

  # load all limite com
  setComFkt_renderToMap(selected_id)
})

observeEvent(input$menu_31_com, {
  selected_id <- input$menu_31_com 

  # flyTo
  flyToCom_renderToMap(selected_id)

  result <- admToList("fokontany", selected_id)
  updateSelectInput(session, "menu_31_fkt", choices = result, selected = "") # NULL
})

observeEvent(input$menu_31_fkt, {
  req(input$menu_31_fkt)
  selected_id <- input$menu_31_fkt 
  # flyTo
  flyToFkt_renderToMap(selected_id)
})

observeEvent(input$menu_31_map_clear, {
  render_clear_all_menu31()
})

observeEvent(input$download_menu31, {
  req(rv_menu31$data_point_to_export)
  tmpdir <- tempdir()
  shinyjs::disable("download_data_zip") 
  
  withProgress(message = "Préparation de l'export...", value = 0, {
    # ---- CSV for points ----
    incProgress(0.2, detail = "Création du fichier CSV...")
    csv_file <- file.path(tmpdir, paste0("data_points_", date_tag, ".csv"))
    write.csv2(rv_menu31$data_point_to_export, csv_file, row.names = FALSE)

    # ---- KML for points ----
    incProgress(0.4, detail = "Export en KML...")
    kml_file <- file.path(tmpdir, paste0("data_points_", date_tag, ".kml"))
    sf::st_write(rv_menu31$data_point_to_export, kml_file, driver = "KML", delete_dsn = TRUE)

    # ---- GeoPackage with all layers ----
    incProgress(0.6, detail = "Génération du GeoPackage...")
    gpkg_file <- file.path(tmpdir, paste0("data_all_", date_tag, ".gpkg"))
    sf::st_write(rv_menu31$data_point_to_export, gpkg_file, layer = "data_points", delete_dsn = TRUE)

    # -- jereo raha ifanadiana
    if(rv_menu31$dis_code == "MG23206") {
      req(rv_menu31$data_routes_current,
        rv_menu31$data_routes_optimales,
        rv_menu31$data_routes_second)
      sf::st_write(rv_menu31$data_routes_current, gpkg_file, layer = "routes_current", append = TRUE)
      sf::st_write(rv_menu31$data_routes_optimales, gpkg_file, layer = "routes_optimales", append = TRUE)
      sf::st_write(rv_menu31$data_routes_second, gpkg_file, layer = "routes_second", append = TRUE)
    }
    # ---- Zip everything ----
    incProgress(0.8, detail = "Compression en ZIP...")
    zip_file <- file.path(tmpdir, paste0("export_data_", date_tag, ".zip"))
    zip::zip(zipfile = zip_file, files = c(csv_file, kml_file, gpkg_file), mode = "cherry-pick")
    # store
    rv_menu31$zip_path <- zip_file
    incProgress(1, detail = "Terminé")
  })
  # Enable download button when ready
  shinyjs::enable("download_data_zip")
})

# ---- Provide ZIP download ----
output$download_data_zip_handler <- downloadHandler(
  filename = function() {
    paste0("export_data_optmisation_", date_tag, ".zip")
  },
  content = function(file) {
    req(rv$zip_path)
    file.copy(rv$zip_path, file)
  },
  contentType = "application/zip"
)

observeEvent(input$download_data_zip, {
  session$sendCustomMessage("triggerDownload", list(id = "download_data_zip_handler"))
})


