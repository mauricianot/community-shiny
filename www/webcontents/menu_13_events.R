# ----===================== variables 
mapDistribution_ready <- reactiveVal(FALSE) 

rv_menu13 <- reactiveValues(
  dis_code = NULL,
  dis_label = NULL,
  type_fs = NULL,
  infos_geo = NULL,
  limit_admin = "com",
  commune = "NONE",
  precipitation = "no_rain",
  site_com = NULL,
  csb_com = NULL,
  data_to_table = NULL,
  layer_title = "Distance CSB",
  rasters = list(),
  rasters_paths = list(),
  isCOMFilter = FALSE,
  markers_csb_site = NULL
)

daty <- format(Sys.Date(), "%Y%m%d")

# -- ==================== functions ============
# Paramètre de couleur
# colors.map <- terrain.colors(100)
# val.raster <- na.omit(val.raster) # Enlever les valeurs NA
# risk.bins <-c(min(val.raster) * 100, max(val.raster) * 100) # Valeur scale (MIN-MAX)
# pal.raster <- colorNumeric(colors.map, risk.bins, na.color = "transparent", alpha = FALSE, reverse = TRUE)

# Define color palettes for each raster
set_raster_palette  <- function(raster_dis, its_palette){
  # Get numeric raster values (remove NA)
  vals <- values(raster_dis)
  vals <- vals[!is.na(vals)]
  # pal_color <- colorNumeric(palette = its_palette, domain = vals, na.color = "transparent")
  pal_color <- colorNumeric(palette = gray.colors(256), domain = vals, na.color = "transparent", alpha = FALSE, reverse = TRUE)
  return(pal_color)
}

# load raster
load_raster_type_menu13_district  <- function(proxy, r_distance, r_temps_min, r_temps_max, r_distance_stars, r_temps_min_stars, r_temps_max_stars, type_fs){
    # remove old rasters and legends first
    proxy <- proxy %>% 
      clearGroup("csb") %>%  
      clearGroup("site") %>%  
      clearGroup("distances") %>% 
      clearGroup("temps_min") %>% 
      clearGroup("temps_max") %>% 
      removeControl("legend_distance") %>% 
      removeControl("legend_temps_min") %>% 
      removeControl("legend_temps_max") %>%
      clearControls()


    # removeControl("legend_distance") %>% removeControl("legend_temps_min") %>% removeControl("legend_temps_max") %>%
    # Make a rounded copy just for querying
    # r_distance_stars_round <- st_apply( r_distance_stars, MARGIN = c(1, 2),  FUN = function(x) round(x, 2) )
    # r_distance_stars_round <- round(r_distance_stars, 2)
    
    # rename
    names(r_distance) <- "distances"
    names(r_temps_min) <- "temps_min"
    names(r_temps_max) <- "temps_max"

    # take palette colors
    pal_distance <- set_raster_palette(r_distance, "viridis")
    pal_temps_min <- set_raster_palette(r_temps_min, "magma")
    pal_temps_max <- set_raster_palette(r_temps_max, "plasma")
    
    # update store
    rv_menu13$rasters <- list(
      distances = r_distance,
      temps_min = r_temps_min,
      temps_max = r_temps_max
    )
    
    # add rasters
    proxy <- proxy %>% leafem::addGeoRaster(r_distance_stars, palette = pal_distance, opacity = 0.8, group = "distances", layerId = "Distance_km") 
    proxy <- proxy %>% leafem::addGeoRaster(r_temps_min_stars, palette = pal_temps_min, opacity = 0.8, group = "temps_min", layerId = "Temps_min_mn")
    proxy <- proxy %>% leafem::addGeoRaster(r_temps_max_stars, palette = pal_temps_max, opacity = 0.8, group = "temps_max", layerId = "Temps_max_mn")
    
    proxy <- proxy %>% leafem::addImageQuery(r_distance_stars, palette = pal_distance, project = TRUE, type = c("mousemove", "click"), prefix = "distance (km):",  group = "distances", layerId = "Distance_km", digits=2)
    proxy <- proxy %>% leafem::addImageQuery(r_temps_min_stars, palette = pal_temps_min, project = TRUE, type = c("mousemove", "click"), prefix = "Temps min (mn):", group = "temps_min",  layerId = "Temps_min_mn", digits=2)
    proxy <- proxy %>% leafem::addImageQuery(r_temps_max_stars, palette = pal_temps_max, project = TRUE, type = c("mousemove", "click"), prefix = "Temps max (mn):", group = "temps_max", layerId = "Temps_max_mn", digits=2)
    
    proxy <- proxy %>% addLegend("bottomleft", pal = pal_distance, values = values(r_distance), title = "Distance (m)", group = "distances", layerId = "legend_diistance")
    proxy <- proxy %>% addLegend("bottomleft", pal = pal_temps_min, values = values(r_temps_min), title = "Temps min (mn)", group = "temps_min", layerId = "legend_temps_min")
    proxy <- proxy %>% addLegend("bottomleft", pal = pal_temps_max, values = values(r_temps_max), title = "Temps max (mn)", group = "temps_max", layerId = "legend_temps_max")

    # Add markers only if data exists
    data_csb_site <- rv_menu13$markers_csb_site
    if (!is.null(data_csb_site) && nrow(data_csb_site) > 0) {
      if (type_fs == "csb"){
        for (i in seq_len(nrow(data_csb_site))) {
          icon_obj <- if (data_csb_site$fs_type[i] == "CSB2") {
            makeSomeIcon(iconCSB2)
          } else {
            makeSomeIcon(iconCSB1)
          }

          proxy <- proxy %>%
            addMarkers(
              lng = data_csb_site$lon[i],
              lat = data_csb_site$lat[i],
              icon = icon_obj,
              label = data_csb_site$csb_proche[i],
              # group = data_csb_site$type_fs[i]
              group = type_fs
            )
        }
      } else{
        label_csb_site <- data_csb_site$site_proche
        img_csb_site <- makeSomeIcon(iconSite)
        proxy <- proxy %>% addMarkers( data = data_csb_site, lng = ~lon, lat = ~lat, icon = img_csb_site, label = label_csb_site, group = type_fs)
      }
    }

    # set group
    proxy <- proxy %>% 
    addLayersControl(
      baseGroups = c("OpenStreetMap (OSM)","Satellite"),
      overlayGroups = c("distances", "temps_min", "temps_max", type_fs),
      options = layersControlOptions(collapsed = FALSE)
    ) %>%
    hideGroup("distances") %>%
    hideGroup("temps_min") %>%
    hideGroup("temps_max") %>%
    hideGroup(type_fs) 
}

load_raster_type_menu13  <- function(selected_id){
  showNotification("Loading raster data...", duration = NULL, id = "loading_raster")
  # Add the selected raster layer
  if (is.null(rv_menu13$dis_code) || is.null(selected_id)) {
    return() 
  }
  
  # output$mapDistribution <- renderLeaflet({ initLeaflet()  %>%  clearControls()}) 
  proxy <- leafletProxy("mapDistribution")

  # remove old
  proxy <- proxy %>% 
    removeControl("legend_distance") %>% 
    removeControl("legend_temps_min") %>% 
    removeControl("legend_temps_max") %>%
    clearControls()

  if (selected_id == "csb"){
    # store title
    rv_menu13$layer_title <- "Distance CSB"
    # ifnd
    if (rv_menu13$dis_code == "MG23206"){
      # store for download
      rv_menu13$rasters_paths <- list(
        distances = "data/raster/ifd_csb_distance.tif",
        temps_min = "data/raster/ifd_csb_min.tif",
        temps_max = "data/raster/ifd_csb_max.tif"
      )
      # prepare loaded
      load_raster_type_menu13_district(proxy, ifd_rast_csb_distance, ifd_rast_csb_min, ifd_rast_csb_max, ifd_rast_csb_distance_stars, ifd_rast_csb_min_stars, ifd_rast_csb_max_stars, selected_id)
    }
    # mnj
    if (rv_menu13$dis_code == "MG23209"){
      # store for download
      rv_menu13$rasters_paths <- list(
        distances = "data/raster/mnj_csb_distance.tif",
        temps_min = "data/raster/mnj_csb_min.tif",
        temps_max = "data/raster/mnj_csb_max.tif"
      )
      # prepare loaded
      load_raster_type_menu13_district(proxy, mnj_rast_csb_distance, mnj_rast_csb_min, mnj_rast_csb_max, mnj_rast_csb_distance_stars, mnj_rast_csb_min_stars, mnj_rast_csb_max_stars, selected_id)
    }
    # nsv
    if (rv_menu13$dis_code == "MG23207"){
      # store for download
      rv_menu13$rasters_paths <- list(
        distances = "data/raster/nsv_csb_distance.tif",
        temps_min = "data/raster/nsv_csb_min.tif",
        temps_max = "data/raster/nsv_csb_max.tif"
      )
      # prepare loaded
      load_raster_type_menu13_district(proxy, nsv_rast_csb_distance, nsv_rast_csb_min, nsv_rast_csb_max, nsv_rast_csb_distance_stars, nsv_rast_csb_min_stars, nsv_rast_csb_max_stars, selected_id)
    }

  }else {
    # store title
    rv_menu13$layer_title <- "Distance Site"
    # ifnd
    if (rv_menu13$dis_code == "MG23206"){
      # store for download
      rv_menu13$rasters_paths <- list(
        distances = "data/raster/ifd_site_distance.tif",
        temps_min = "data/raster/ifd_site_min.tif",
        temps_max = "data/raster/ifd_site_max.tif"
      )
      # prepare loaded
      load_raster_type_menu13_district(proxy, ifd_rast_site_distance, ifd_rast_site_min, ifd_rast_site_max, ifd_rast_site_distance_stars, ifd_rast_site_min_stars, ifd_rast_site_max_stars, selected_id)
    }
    # mnj
    if (rv_menu13$dis_code == "MG23209"){
      # store for download
      rv_menu13$rasters_paths <- list(
        distances = "data/raster/mnj_site_distance.tif",
        temps_min = "data/raster/mnj_site_min.tif",
        temps_max = "data/raster/mnj_site_max.tif"
      )
      # prepare loaded
      load_raster_type_menu13_district(proxy, mnj_rast_site_distance, mnj_rast_site_min, mnj_rast_site_max, mnj_rast_site_distance_stars, mnj_rast_site_min_stars, mnj_rast_site_max_stars, selected_id)
    }
    # nsv
    if (rv_menu13$dis_code == "MG23207"){
      # store for download
      rv_menu13$rasters_paths <- list(
        distances = "data/raster/nsv_site_distance.tif",
        temps_min = "data/raster/nsv_site_min.tif",
        temps_max = "data/raster/nsv_site_max.tif"
      )
      # prepare loaded
      load_raster_type_menu13_district(proxy, nsv_rast_site_distance, nsv_rast_site_min, nsv_rast_site_max, nsv_rast_site_distance_stars, nsv_rast_site_min_stars, nsv_rast_site_max_stars, selected_id)
    }
  }

  # set raster
  proxy
  # remove notification
  removeNotification("loading_raster")

}

load_markers_csb_site   <- function(selected_id){
  if (selected_id == "csb"){
    # csb_proche, fs_type,  lon,  lat 
    sql_all_csb <- sql_all_csb_menu13(rv_menu13$dis_code)
    result <- dbGetQuery(con, sql_all_csb)
    rv_menu13$markers_csb_site <- result
  }else{
    # site_proche, lon, lat 
    sql_all_site <- sql_all_site_menu13(rv_menu13$dis_code)
    result <- dbGetQuery(con, sql_all_site)
    rv_menu13$markers_csb_site <- result
  }
}

# clear
render_clear_all_menu13 <- function(){
  updateSelectInput(session, "menu_13_typefs", selected = "") 
  updateSelectInput(session, "menu_13_info_geo", selected = "")  
  updateSelectInput(session, "menu_13_precipitation", selected = "") 
  updateSelectInput(session, "menu_13_limite_admin", selected = "")  
  updateSelectInput(session, "menu_13_list_admin", "Commune",  choices = c(" " = ""), selected = "")  
}

# ===================== render
# render filtre
output$bloc_attributesFilter_13 <- renderUI({
    menu_13_filter
})

# render Leaflet 
output$mapDistribution <- renderLeaflet({
  initLeaflet()
})

output$title_map_menu_13_text <- renderText({
  selected <- rv_menu13$layer_title 
  if (selected == "Distance CSB") {
    "Distance CSB"
  } else {
    "Distance Site" 
  }
})

# ====================== observe
# Wait 1 second for map ready
observe({
  invalidateLater(1000, session)
  if (!mapDistribution_ready()) {
      mapDistribution_ready(TRUE)
  }
})

# Disable 'menu_13_bloc-precipitation' on init
observe({
  shinyjs::delay(100, shinyjs::disable("menu_13_precipitation")) 
  shinyjs::delay(100, shinyjs::disable("menu_13_bloc-precipitation")) 
})

# ====================== events
# filter au niveau administratif
observeEvent(input$menu_13_dis, {
  selected_id <- input$menu_13_dis 
  selected_label <- names(districts)[which(districts == selected_id)]
  # store
  rv_menu13$dis_code <- input$menu_13_dis 
  rv_menu13$dis_label <- if(length(selected_label) > 0) selected_label else NA_character_ 

  # load feature; keep geojson not postgis via performance of the query
  setDis_renderToMap(selected_id, "mapDistribution")
  # Force re-render
  output$mapDistribution <- renderLeaflet({ initLeaflet()}) 

  # clear all input
  render_clear_all_menu13()
  
})

observeEvent(input$menu_13_typefs, {
  req(input$menu_13_typefs)  
  selected_id <- input$menu_13_typefs 
  rv_menu13$type_fs <- input$menu_13_typefs # csb, site

  # load markers csb or site
  load_markers_csb_site(selected_id)

  # load raster csb, site
  load_raster_type_menu13(selected_id)
})

observeEvent(input$menu_13_precipitation, {
  req(input$menu_13_precipitation)  
  selected_id <- input$menu_13_precipitation 
  rv_menu13$precipitation <- input$menu_13_precipitation # no_rain, with_rain
})

observeEvent(input$menu_13_limite_admin, {
  req(input$menu_13_limite_admin)  
  selected_id <- input$menu_13_limite_admin 
  rv_menu13$limit_admin <- input$menu_13_limite_admin # com, fkt
  
  # si fkt lister toutes les communes dans la menu_13_list_admin
  if (selected_id == "fkt"){
    rv_menu13$isCOMFilter <- TRUE
    sql_all_com <- sql_all_com_menu13(rv_menu13$dis_code, rv_menu13$type_fs)
    result <- dbGetQuery(con, sql_all_com)
    updateSelectInput(session, "menu_13_list_admin", choices = result, selected = "") # NULL
  }else{
    # set null
    rv_menu13$isCOMFilter <- FALSE
    updateSelectInput(session, "menu_13_list_admin", "Commune",  choices = c(" " = ""), selected = "")  
  }
})

observeEvent(input$menu_13_list_admin, {
  req(input$menu_13_list_admin)  
  selected_id <- input$menu_13_list_admin 
  rv_menu13$commune <- input$menu_13_list_admin 
})

observeEvent(input$menu_13_info_geo, {
  selected_id <- input$menu_13_info_geo 
  rv_menu13$infos_geo <- input$menu_13_info_geo

  if (selected_id == "distance"){
    # shinyjs::hide("menu_13_bloc-precipitation")
    shinyjs::disable("menu_13_bloc-precipitation")
  }
  if (selected_id == "temps"){
    # shinyjs::show("menu_13_bloc-precipitation")
    shinyjs::enable("menu_13_bloc-precipitation") 
  }
})

# show info on raster
observeEvent(input$mapDistribution_click, {
  # click <- input$mapDistribution_click
  # 
  # if (is.null(click) || is.null(input$mapDistribution_groups)) return()
  # 
  # # Loop through visible groups & check raster values in order
  # for (grp in input$mapDistribution_groups) {
  #   if (grp %in% names(rv_menu13$rasters)) {
  #     val <- terra::extract(rv_menu13$rasters[[grp]], cbind(click$lng, click$lat))[, 2]
  #     if (!is.na(val)) {
  #       leafletProxy("mapDistribution") %>%
  #         clearPopups() %>%
  #         addPopups(
  #           lng = click$lng,
  #           lat = click$lat,
  #           popup = paste0(grp, " value: ", round(val, 2))
  #         )
  #       break
  #     }
  #   }
  # }
})

# show info on the DT
observeEvent(input$menu_13_map_trace, {
 queryToTable <- NULL 
 if (!is.null(rv_menu13$dis_code) && rv_menu13$dis_code != "" &&
      !is.null(rv_menu13$type_fs) && rv_menu13$type_fs != "" &&
      !is.null(rv_menu13$infos_geo) && rv_menu13$infos_geo != "" &&
      !is.null(rv_menu13$limit_admin) && rv_menu13$limit_admin != "") {

    # load data in progress
    withProgress(message = 'Préparation de données', detail = 'Starting...', value = 0, {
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
        # alaina ny reactValue
        disCode <- rv_menu13$dis_code
        typeFs <- rv_menu13$type_fs
        infoGeo <- rv_menu13$infos_geo
        limit_admin <- rv_menu13$limit_admin
        rain_position <-  rv_menu13$precipitation 
        isCOMFilter <- rv_menu13$isCOMFilter
        com_value <-  rv_menu13$commune 
        # check info
        if (infoGeo == "distance"){ 
           queryToTable <- sql_filtre_attribution_distance(disCode, limit_admin, typeFs, isCOMFilter, com_value)
        }
        if (infoGeo == "temps"){
          queryToTable <- sql_filtre_attribution_temps(disCode, limit_admin, typeFs, rain_position, isCOMFilter, com_value)
        }

        # test
        # cat("queryToTable", queryToTable , "\n")
      


        # prepare into table
        incProgress(0.2, detail = "Préparation de la liste...")
        sf_toTable <- dbGetQuery(conn, queryToTable)
        if (!is.null(sf_toTable) && nrow(sf_toTable) > 0) {
          # store hanaovana table
          rv_menu13$data_to_table <- sf_toTable

          # afficher raster
          # his shows color only for elevation
          # load_raster_menu13()
        }

      }, error = function(e) {
          showNotification(paste("Database query error ", e$message), type = "error", duration = NULL)
          warning("Database query failed:", e$message)
      }, finally = {
        if (!is.null(conn)) {  dbDisconnect(conn) }
      })
      # terminate progress
    
     incProgress(1.0, detail = "Done.")
    }) # ---
  }
})

observeEvent(input$menu_13_map_clear, {
  # Force re-render
  output$mapDistribution <- renderLeaflet({ initLeaflet() %>%  clearControls()})  
  
  # remove store
  rv_menu13$dis_code = NULL
  rv_menu13$dis_label = NULL
  rv_menu13$type_fs = NULL
  rv_menu13$infos_geo = NULL
  rv_menu13$limit_admin = "com"
  rv_menu13$commune = "NONE"
  rv_menu13$precipitation = "no_rain"
  rv_menu13$site_com = NULL
  rv_menu13$csb_com = NULL
  rv_menu13$data_to_table = NULL
  rv_menu13$layer_title = "Distance CSB"
  rv_menu13$rasters = list()
  rv_menu13$rasters_paths = list()
  rv_menu13$isCOMFilter = FALSE
  rv_menu13$markers_csb_site = NULL
 
  # clear all input
  render_clear_all_menu13()
  # remove dis
  updateSelectInput(session, "menu_13_dis", selected = "") 
})

# ====================== renderTable 
output$bloc_attributesResult_13 <- renderUI({
  # Check if data is available
  if (is.null(rv_menu13$data_to_table) || nrow(rv_menu13$data_to_table) == 0) {
    showNotification("Aucune données à afficher", type = "warning", duration = 6)
    return(NULL)  # Don't render the table if no data
  }
  DT::dataTableOutput("data_table_distribution") 
})

# ===================== for DT for table 
output$data_table_distribution <- DT::renderDataTable({
  datatable(
    rv_menu13$data_to_table,
    # extensions = c('Buttons'),  # Load buttons extension
    options = list(
      #search = NULL,  
      scrollY = TRUE,
      scrollX = TRUE,
      scrollCollapse = TRUE, 
      pageLength = 5,  
      #lengthMenu = c(5, 10, 25, 50), 
      # dom = 'lfrtip',  
      dom = 'tip',  # lfrtipB 'B' stands for buttons, 'frtip' for default table layout
      columnDefs = list(
        list(targets = 0, visible = FALSE)  # Hiding the `id` column if it's not needed
      ),
      language = list(
        search = "Rechercher", 
        lengthMenu = "Afficher _MENU_ entités",
        info = "Affichage de _START_ à _END_ sur _TOTAL_ entités",
        infoEmpty = "Aucune entité trouvée",
        paginate = list(
          previous = "Précédent", 
          `next`  = "Suivant" 
        )
      )
    ),
    #class = 'display', 
    style = "bootstrap",
    rownames = FALSE
  ) #%>%
  # htmlwidgets::onRender('
  #   function(el, x) {
  #     $(el).find("thead th").css({"background-color": "blue", "color": "white", "font-weight": "bold", "text-align": "center"});
  #     $(el).closest(".dataTables_scroll").css("overflow-x", "auto");
  #     $(el).find(".dataTables_scrollBody").css({"overflow-y": "auto",  "overflow-x": "auto", "max-height": "250px", "text-align": "center"});
  #   }
  # ')
})

# Event for CSV download button
output$download_csv_menu13 <- downloadHandler(
  filename = function() {
    paste("data_table_", rv_menu13$dis_label, "_", input$menu_13_typefs, "_", daty, ".csv", sep = "")
  },
  content = function(file) {
    # req(rv_menu13$data_to_table)
    x <- rv_menu13$data_to_table
    if (is.null(x) && !is.na(x) ) {
      showNotification("Les données ne sont pas prêts au téléchargement.", type = "error")
      return(NULL)
    }
    # write.csv "," write.csv2 ";"
    write.csv2(rv_menu13$data_to_table, file, row.names = FALSE, na = "")
  }
)

# Event for TIF download button
output_tif_ready <- reactive({
  x <- rv_menu13$rasters_paths
  !is.null(x$distances) && !is.na(x$distances) &&
  !is.null(x$temps_min) && !is.na(x$temps_min) &&
  !is.null(x$temps_max) && !is.na(x$temps_max) 
})


output$download_tif_menu13 <- downloadHandler(
  filename = function() {
    paste0("rasters_", rv_menu13$dis_label, "_", input$menu_13_typefs, "_", daty, ".zip")
  },
  content = function(file) {
    paths <- rv_menu13$rasters_paths
    # req(paths)
    # req(all(file.exists(unlist(paths))))
   
    # if (is.null(paths) || any(!file.exists(unlist(paths)))) {
    if (!output_tif_ready()) {
      showNotification("Les fichiers raster ne sont pas prêts au téléchargement.", type = "error")
      return(NULL)
    }

    # Copy originals to temp files to control naming in ZIP
    temp_files <- file.path(tempdir(), paste0(names(paths), ".tif"))
    mapply(file.copy, paths, temp_files, overwrite = TRUE)
    
    # Create zip archive from copied files
    zip::zip(zipfile = file, files = temp_files, mode = "cherry-pick")
  },
  contentType = "application/zip"
)