# ----================== variables =============
mapFiltre_ready <- reactiveVal(FALSE) 

rv_menu12 <- reactiveValues(
  dis_code = NULL,
  type_fs = NULL,
  infos_geo = NULL,
  site_com = NULL,
  csb_com = NULL,
  distances_value = 0,
  temps_value = 0,
  data_to_table = NULL,
  data_point_depart = NULL,
  fsData_menu12 = NULL
)

# -- ===================  render filtre
output$blocFiltre_12 <- renderUI({
    menu_12_filter
})

# render Leaflet 
output$mapFiltre <- renderLeaflet({
  initLeaflet()
})

# Render the data table in the UI
output$bloc_attributesTable_12 <- renderUI({
  # Check if data is available
  if (is.null(rv_menu12$data_to_table) || nrow(rv_menu12$data_to_table) == 0) {
    showNotification("Aucune données à afficher", type = "error", duration = 6)
    return(NULL)  # Don't render the table if no data
  }
  # Render 
  # HTML(paste0(buildTabletoExport_PointDepart()))
  # DT::dataTableOutput("data_table")  
  
  # Render the point de départ 
  div_content <- HTML(paste0(buildTabletoExport_PointDepart()))
  
  # Render the data table output
  data_table_output <- DT::dataTableOutput("data_table")  
  div(
    #style = "width: 100%; height: 90%; padding: 10px; z-index: 2;", 
    div_content,  
    div(#style = "margin-top : 10px; width: 100%; max-height: 400px;",     
      data_table_output   
    )
  )
})

# ===================== for DT for table 
output$data_table <- DT::renderDataTable({
  datatable(
    rv_menu12$data_to_table,
    options = list(
      scrollY = TRUE,
      scrollX = TRUE,
      scrollCollapse = TRUE,
      pageLength = 5,
      #lengthMenu = c(5, 10, 25, 50),
      dom = 'tip', #ltip
      columnDefs = list(
        list(targets = 0, visible = FALSE)
      ),
      language = list(
        lengthMenu = "Afficher _MENU_ entités",
        info = "Affichage de _START_ à _END_ sur _TOTAL_ entités",
        infoEmpty = "Aucune entité trouvée",
        paginate = list(
          previous = "Précédent",
          `next` = "Suivant"
        )
      )
    ),
    style = "bootstrap",
    rownames = FALSE
  )
})

# Event for CSV download button
output$download_csv_menu12 <- downloadHandler(
  filename = function() {
    paste("data_table_", format(Sys.Date(), "%Y%m%d"), ".csv", sep = "")
  },
  content = function(file) {
    req(rv_menu12$data_to_table)
    # write.csv "," write.csv2 ";"
    write.csv2(rv_menu12$data_to_table, file, row.names = FALSE)
  }
)

# Event for Excel download button
output$download_excel_menu12 <- downloadHandler(
  filename = function() {
    paste("data_table_", format(Sys.Date(), "%Y%m%d"), ".xlsx", sep = "")
  },
  content = function(file) {
    req(rv_menu12$data_to_table)
    write.xlsx(rv_menu12$data_to_table, file, rowNames = FALSE)
  }
)

# Wait 1 second for map ready
observe({
  invalidateLater(1000, session)
  if (!mapFiltre_ready()) {
      mapFiltre_ready(TRUE)
  }
})
# get query intesects to list occupation du sol
# source("www/sql_file/sql_intersects.R", local = TRUE)

# -- =================== callback ==============
admToList_menu_12 <- function(dis_code, tbl_prefix) {
  # commune, com_code
  query <- sql_filtre_geo_commune(dis_code,  tbl_prefix)
  result <- dbGetQuery(con, query)
  # build
  result <- c(" " = "", setNames(result$com_code, result$commune))
  return(result)
}

admToList_site_csb_menu_12 <- function(com_code, tbl_prefix){
  # trimmed <- trimws(tbl_prefix)
  if (tbl_prefix == "csb"){
    query_csb <- sql_filtre_geo_csb(com_code)
    result <- dbGetQuery(con, query_csb)
    # result <- c(" " = "", setNames(result$com_code, result$csb_proche)) # raha ampidirina ny com_code anaty sql

    # return(result)
    return(result$csb_proche)
  }
  if (tbl_prefix == "site"){
    query_site <- sql_filtre_geo_site(com_code)
    result <- dbGetQuery(con, query_site)
    # result <- c(" " = "", setNames(result$com_code, result$site_proche))

    # return(result)
    return(result$site_proche)
  }
}

render_clear_all <- function(isALL){
  updateSelectInput(session, "menu_12_com", choices = c(" " = ""), selected = "") 
  updateSelectInput(session, "menu_12_nom_fs", choices = c(" " = ""), selected = "")  
  updateSelectInput(session, "menu_12_site_communautaire", choices = c(" " = ""), selected = "") 
  updateSelectInput(session, "menu_12_info_geo", selected = "")  
  updateSelectInput(session, "menu_12_distances_value", selected = "") 
  updateSelectInput(session, "menu_12_temps_value", selected = "") 
  if (isALL == "ALL") {
    updateSelectInput(session, "menu_12_typefs", selected = "")  
  }
}

clear_layers_on_map_menu12 <- function(){
  # clear map
  leafletProxy("mapFiltre") %>% 
    clearMarkers() %>% 
    clearGroup("depart")%>% 
    clearGroup("menage_distance") %>%
    removeControl(layerId = "legend_csb_site")
}

buildTabletoExport_PointDepart <- function(){
  xval <- rv_menu12$data_point_depart
  info_geo <- xval$infoGeo
  info_geo_td <- NULL
  img_depart <- base64enc::dataURI(file = paste0("www/img/icons/", xval$icon_depart), mime = "image/png")
  
  if (info_geo == "distance"){
    info_geo_td <- paste0("Distance parcours: ",  xval$distance)
  }
  else{
    info_geo_td <- paste0("Temps parcours: ",  xval$tempsValue)
  }
  
  htmlContents <- glue('
    <table id="Matable"
       class="table table-bordered"
       style="width:100%; margin-bottom:5px;">
      <tbody>
        <tr class="bg-primary" style="color:white; text-align:center; font-weight:bold;">
          <td>Lieu de départ</td>
          <td>Longitude</td>
          <td>Latitude</td>
          <td>Informations géographiques</td>
        </tr>
    
        <tr style="font-family:Calibri, Arial;">
          <td style="text-align:center;">
            <img src="{img_depart}"
                 style="width:20px;height:20px;margin-right:5px;">
            <b>{xval$lieu_depart}, {xval$nom_depart}</b>
          </td>
          <td style="text-align:center;">{xval$start_lng}</td>
          <td style="text-align:center;">{xval$start_lat}</td>
          <td>{info_geo_td}</td>
        </tr>
      </tbody>
    </table>
  ')
  return(as.character(htmlContents))
}


#-- ================= events ===========
# filter au niveau administratif
observeEvent(input$menu_12_dis, {
  selected_id <- input$menu_12_dis 
  rv_menu12$dis_code <- input$menu_12_dis 

  # load feature; keep geojson not postgis via performance of the query
  setDis_renderToMap(selected_id, "mapFiltre")
  output$mapFiltre <- renderLeaflet({ initLeaflet() })  # Force re-render

  # clear all input
  render_clear_all("ALL")
 
  # keep all formation sanitaire, needed raha tiana haseho globalement ny fs rehetra
  update_fs_list(7, selected_id, "menu_12_nom_fs", "menu_12")
})

observeEvent(input$menu_12_typefs, {
  result <- NULL
  selected_id <- input$menu_12_typefs 
  rv_menu12$type_fs <- input$menu_12_typefs 

  # clear map
  clear_layers_on_map_menu12()
  # remove the input below
  render_clear_all("BELOW")

  # check csb, site
  if (selected_id == "csb"){
    shinyjs::hide("menu_12_zone_site_communautaire")
    updateSelectInput(session, "menu_12_site_communautaire", choices = c(" " = ""),  selected = "") # NULL

    # lister commune dans distance_csb
    shinyjs::show("menu_12_bloc-fs")
    result <- admToList_menu_12(rv_menu12$dis_code, "csb")
  }
  if (selected_id == "site"){
    shinyjs::hide("menu_12_bloc-fs")
    updateSelectInput(session, "menu_12_nom_fs", choices = c(" " = ""),  selected = "")  
 
    # lister commune dans distance_site
    shinyjs::show("menu_12_zone_site_communautaire")
    result <- admToList_menu_12(rv_menu12$dis_code, "site")
  }

  # lister commune
  updateSelectInput(session, "menu_12_com", choices = result, selected = "")  
})

observeEvent(input$menu_12_com, {
  # chef if exist fs choice
  req(rv_menu12$type_fs)
  selected_id <- input$menu_12_com 
  if (rv_menu12$type_fs == "site"){
    result <- admToList_site_csb_menu_12(selected_id, "site")
    updateSelectInput(session, "menu_12_site_communautaire",  choices = result, selected = "")  
  }
  
  if (rv_menu12$type_fs == "csb"){
    result <- admToList_site_csb_menu_12(selected_id, "csb")
    updateSelectInput(session, "menu_12_nom_fs", choices = result, selected = "") 
  }
})

observeEvent(input$menu_12_info_geo, {
  selected_id <- input$menu_12_info_geo 
  rv_menu12$infos_geo <- input$menu_12_info_geo

  if (selected_id == "distance"){
    shinyjs::show("menu_12_zone_distances_value")
    shinyjs::hide("menu_12_zone_temps_value")
  }
  if (selected_id == "temps"){
    shinyjs::hide("menu_12_zone_distances_value")
    shinyjs::show("menu_12_zone_temps_value")
  }
})

# ======================= only apetraka fotsiny ny reactValue
observeEvent(input$menu_12_site_communautaire, {
  req(input$menu_12_site_communautaire)  # Ensure the input is not NULL or empty
  rv_menu12$site_com <- input$menu_12_site_communautaire 
})

observeEvent(input$menu_12_nom_fs, {
  req(input$menu_12_nom_fs)  
  rv_menu12$csb_com <- input$menu_12_nom_fs 
})

observeEvent(input$menu_12_distances_value, {
  req(input$menu_12_distances_value)  
  rv_menu12$distances_value <- input$menu_12_distances_value 
})

observeEvent(input$menu_12_temps_value, {
  req(input$menu_12_temps_value)  
  rv_menu12$temps_value <- input$menu_12_temps_value 
})

# ======================= si on veut afficher les fs du depart
observeEvent(input$fs_menu_12_on_map, {
  if (!is.null(rv_menu12$fsData_menu12)) {
    showFsOnMap("mapFiltre", "data_points_fs_menu_12", rv_menu12$fsData_menu12)
  }
})

# ======================= Afficher sur la carte et dans DT
observeEvent(input$menu_12_map_trace, {
  # clear map
  clear_layers_on_map_menu12()
  # set NULL
  distance_value <- 0
  temps_value <- 0
  queryToMap <-  NULL 
  queryToTable <- NULL

  icon_depart <- NULL
  icon_legend <- NULL
  lng_from <- NULL
  lat_from <- NULL
  positionDepart <- NULL
  site_csb_Depart <- NULL
  polygon_colors <- NULL
  polygon_classe <- NULL
  legend_added <- FALSE

  if (!is.null(rv_menu12$dis_code) && rv_menu12$dis_code != "" &&
      !is.null(rv_menu12$type_fs) && rv_menu12$type_fs != "" &&
      !is.null(rv_menu12$infos_geo) && rv_menu12$infos_geo != "") {
      
    # instance map
    proxy <- leafletProxy("mapFiltre")

    # load data in progress
    withProgress(message = 'Préparation de données', detail = 'Starting...', value = 0, {
      tryCatch({
        incProgress(0.1, detail = "Préparation de la requête...")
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
        disCode <- rv_menu12$dis_code
        typeFs <- rv_menu12$type_fs
        infoGeo <- rv_menu12$infos_geo
        distance <-  rv_menu12$distances_value 
        tempsValue <- rv_menu12$temps_value 

        # type FS
        if (typeFs == "csb") {
          csbCom <- rv_menu12$csb_com

          # infoGeo distance *1000, temps * 60
          if (infoGeo == "distance"){ 
            #if (!is.null(distance) && !is.na(distance) ) {distance_value <- as.numeric(distance) } 
            queryToMap <- sql_filtre_geo_map_csb("distance", distance, csbCom, disCode)
            queryToTable <- sql_filtre_geo_table_csb("distance", distance, csbCom, disCode)
          }
          if (infoGeo == "temps"){
            #if(!is.null(tempsValue) && !is.na(tempsValue) ){ temps_value <- as.numeric(tempsValue) }
            queryToMap <- sql_filtre_geo_map_csb("temps", tempsValue, csbCom, disCode)
            queryToTable <- sql_filtre_geo_table_csb("temps", tempsValue, csbCom, disCode)
          }
        }
        if (typeFs == "site") {
          siteCom <- rv_menu12$site_com
          # infoGeo
          if (infoGeo == "distance"){
            #if (!is.null(distance) && !is.na(distance) ) {distance_value <- as.numeric(distance) }
            queryToMap <- sql_filtre_geo_map_site("distance", distance, siteCom, disCode)
            queryToTable <- sql_filtre_geo_table_site("distance", distance, siteCom, disCode)
          }
          if (infoGeo == "temps"){
            #if(!is.null(tempsValue) && !is.na(tempsValue) ){ temps_value <- as.numeric(tempsValue) }
            queryToMap <- sql_filtre_geo_map_site("temps", tempsValue, siteCom, disCode)
            queryToTable <- sql_filtre_geo_table_site("temps", tempsValue, siteCom, disCode)
          }
        }
      
        # test
        # cat("queryToTable: ", queryToTable , "\n")
        # cat("========================", "\n")
        # cat("queryToMap: ", queryToMap , "\n")

        # prepare into table
        incProgress(0.2, detail = "Préparation de la liste...")
        sf_toTable <- dbGetQuery(conn, queryToTable)
        if (!is.null(sf_toTable) && nrow(sf_toTable) > 0) {
          # Access the first row by index to take lon&lat site or csb
          first_row <- sf_toTable[1, ]
          lng_from <- as.numeric(first_row["lon_center"])
          lat_from <- as.numeric(first_row["lat_center"])
          positionDepart <- first_row["position_depart"]
          if (typeFs == "csb"){ 
            site_csb_Depart <- "Formation sanitaire"
            if (first_row["fs_type"] == "CSB1"){
              icon_depart <- makeSomeIcon(iconCSB1) 
              icon_export <- "blue-plus.png"
              icon_legend <- iconCSB1
            }
            if (first_row["fs_type"] == "CSB2"){
              icon_depart <- makeSomeIcon(iconCSB2) 
              icon_export <- "red-plus.png"
              icon_legend <- iconCSB2
            }
          }
          if (typeFs == "site"){ 
            site_csb_Depart <- "Site communautaire"
            icon_depart <- makeSomeIcon(iconSite) 
            icon_export <- "site.png"
            icon_legend <- iconSite
          }

          # atsipy anaty df dia laahatra araka ny order_field
          df_simple <- sf_toTable %>%
            select(id, distance_m, time_no_rain, time_rain, lon_menage, lat_menage, batiment, population, commune, fokontany) %>% 
              mutate(
                time_no_rain = paste0(
                  floor(time_no_rain), "m ",  
                  round((time_no_rain %% 1) * 60), "s"  
                ),

                time_rain = paste0(
                  floor(time_rain), "m ",  
                  round((time_rain %% 1) * 60), "s" 
                )
              )

            # store hanaovana table
            rv_menu12$data_to_table <- df_simple

          # prepare point depart export
          rv_menu12$data_point_depart <- list(
            start_lng = round(lng_from, 5),
            start_lat = round(lat_from, 5),
            lieu_depart = site_csb_Depart,
            nom_depart = positionDepart,
            icon_depart = icon_export, 
            infoGeo = rv_menu12$infos_geo,
            distance =  rv_menu12$distances_value, 
            tempsValue = rv_menu12$temps_value 
          )
 
          # prepare into map
          incProgress(0.5, detail = "Préparation de la carte...")
          sf_toMap <- st_read(conn, query = queryToMap) 
          incProgress(0.6, detail = "Données filtrées...")

          # Add polygon legend dynamically based on colors from sf_toMap$couleur
          polygon_colors <- unique(sf_toMap$couleur)
          polygon_classe <- unique(sf_toMap$classe)
                   
          # get its bounding box
          bounds <- st_bbox(sf_toMap)
          # Convert bounding box to numeric values
          distance_xmin <- as.numeric(bounds["xmin"])
          distance_ymin <- as.numeric(bounds["ymin"])
          distance_xmax <- as.numeric(bounds["xmax"])
          distance_ymax <- as.numeric(bounds["ymax"])
          
          # Add add marker
          proxy <- proxy %>%
            # clearShapes() %>% 
            clearGroup("depart")%>% 
            clearGroup("menage_distance") %>%
            addMarkers( 
                lng = lng_from, 
                lat = lat_from, 
                icon = icon_depart, 
                label = positionDepart,
                group = "depart" 
            ) %>%
            fitBounds(distance_xmin, distance_ymin, distance_xmax, distance_ymax)

          # add polygon
          incProgress(0.6, detail = "Chargement des ménages sur la carte...")
          for(i in 1:nrow(sf_toMap)) {
            polygon <- sf_toMap[i, ]
            proxy <- proxy %>%
              addPolygons(
                layerId = paste("plg_", polygon$id),
                data = polygon,
                color = polygon$couleur, #"#46114d",
                fillColor = "transparent",   
                weight = 3,
                opacity = 0.8,
                fillOpacity = 0.1,
                label = polygon$id,
                group = "menage_distance",
                popup = paste("Polygon ID: ", polygon$id) 
              )
          }
 
          # remove the previous legend first
          proxy <- proxy %>%
            # clearControls() %>%
            # removeControl("legend_csb_site") %>%
            removeControl(layerId = "legend_csb_site")

          # add legend for marker & polygons
          polygon_legend <- paste0(
            "<div style='margin-top:3px;'>",
              "<span style='display:inline-block; width:20px; height:12px; background:", 
              polygon_colors, "; border:1px solid #000; margin-right:5px;'></span>",
              polygon_classe,
            "</div>",
            collapse = ""
          )

          # full legend (marker + polygons)
          legend_html <- HTML(paste0(
            "<div style='background:white; padding:5px; border-radius:4px;'>
              <b>Légende</b><br>
              <img src='", icon_legend, "' width='20' height='20'> Départ
              <br><br>
              <b>", infoGeo, "</b><br>",
              polygon_legend,
            "</div>"
          ))

          # add legend    
          proxy <- proxy %>%
            addControl(legend_html, position = "bottomright", layerId = "legend_csb_site")

          # load map
          proxy

        } else{
          showNotification("Aucune données pour ce filtre", type = "warning", duration = 6)
        }
      }, error = function(e) {
          showNotification(paste("Database query error ", e$message), type = "error", duration = NULL)
          warning("Database query failed:", e$message)
      }, finally = {
        if (!is.null(conn)) {  dbDisconnect(conn) }
      })
      # terminate progress
      incProgress(1.0, detail = "Done.")
    }) # ---- ============ END of progress
  }
  else{
     null_msg <- paste("❌ Vous n'avez pas choisi; informations geographiques ou type de formation sanitaire")
    showNotification(null_msg, type = "error", duration = 6)
  }
})

# ===================== manadio ny carte sy table
observeEvent(input$menu_12_map_clear, {
  # clear map
  clear_layers_on_map_menu12()

  # Force re-render
  output$mapFiltre <- renderLeaflet({ initLeaflet() })  
  
  # remove store
  rv_menu12$dis_code = NULL
  rv_menu12$type_fs = NULL
  rv_menu12$infos_geo = NULL
  rv_menu12$site_com = NULL
  rv_menu12$csb_com = NULL
  rv_menu12$distances_value = NULL
  rv_menu12$temps_value = NULL
  rv_menu12$data_to_table = NULL
  
  # clear all input
  render_clear_all("ALL")

  # set blank in district
  updateSelectInput(session, "menu_12_dis", selected = "") 
})

# ===================== mi exporter ny  table ho csv na geopack
observeEvent(input$menu_12_map_export, {
 
})

