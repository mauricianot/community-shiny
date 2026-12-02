library(shiny)
library(shinydashboard)
library(shinyjs)
library(shiny.i18n)
library(shinyBS)
library(shinyWidgets)
library(shinycssloaders) 
library(shinybusy)
library(dipsaus)
library(sp) # read RDS
library(mgcv) # use GAM

# for map
library(leaflet)
library(leaflet.extras)

# Needed for onRender() for DOM
library(htmlwidgets)  
library(htmltools) 
library(fontawesome)  

# for db 
library(DBI)
library(RPostgres)
library(sf)
library(glue)  

library(DT)
library(readr) 
library(dplyr)  
library(tibble) 
library(rmarkdown) 
library(knitr) 

# library(geojsonio)
library(jsonlite)
library(httr)

# for export
# before calling webshot2
# or use ~/.Renviron
Sys.setenv(CHROMOTE_CHROME = "/usr/bin/google-chrome")
library(webshot2)
library(base64enc)
library(openxlsx)

# raster
library(leafem)
library(stars)
library(terra)
library(zip)  

library(reactable)

# main contents
htmlLalana <- readLines("data/main_contents/ui_lalana_main.txt", warn = FALSE)
htmlHope <- readLines("data/main_contents/ui_hope_main.txt", warn = FALSE)
htmlOptimisation <- readLines("data/main_contents/ui_optimisation_main.txt", warn = FALSE)
htmlPlaning <- readLines("data/main_contents/ui_planing_main.txt", warn = FALSE)

#en
htmlLalana_en <- readLines("data/main_contents/ui_lalana_main_en.txt", warn = FALSE)
htmlHope_en <- readLines("data/main_contents/ui_hope_main_en.txt", warn = FALSE)
htmlOptimisation_en <- readLines("data/main_contents/ui_optimisation_main_en.txt", warn = FALSE)
htmlPlaning_en <- readLines("data/main_contents/ui_planing_main_en.txt", warn = FALSE)

# IFANADIANA
ifd_rast_csb_distance <- terra::rast("data/raster/ifd_csb_distance.tif")
ifd_rast_csb_min <- terra::rast("data/raster/ifd_csb_min.tif")
ifd_rast_csb_max <- terra::rast("data/raster/ifd_csb_max.tif")
ifd_rast_site_distance <- terra::rast("data/raster/ifd_site_distance.tif")
ifd_rast_site_min <- terra::rast("data/raster/ifd_site_min.tif")
ifd_rast_site_max <- terra::rast("data/raster/ifd_site_max.tif")

# Optional: downsample to improve speed
ifd_rast_csb_distance <- terra::aggregate(ifd_rast_csb_distance, fact = 2)
ifd_rast_csb_min <- terra::aggregate(ifd_rast_csb_min, fact = 2)
ifd_rast_csb_max <- terra::aggregate(ifd_rast_csb_max, fact = 2)
ifd_rast_site_distance <- terra::aggregate(ifd_rast_site_distance, fact = 2)
ifd_rast_site_min <- terra::aggregate(ifd_rast_site_min, fact = 2)
ifd_rast_site_max <- terra::aggregate(ifd_rast_site_max, fact = 2)

# Convert once, outside your function
ifd_rast_csb_distance_stars <- st_as_stars(raster::raster(ifd_rast_csb_distance))
ifd_rast_csb_min_stars <- st_as_stars(raster::raster(ifd_rast_csb_min))
ifd_rast_csb_max_stars <- st_as_stars(raster::raster(ifd_rast_csb_max))
ifd_rast_site_distance_stars <- st_as_stars(raster::raster(ifd_rast_site_distance))
ifd_rast_site_min_stars <- st_as_stars(raster::raster(ifd_rast_site_min))
ifd_rast_site_max_stars <- st_as_stars(raster::raster(ifd_rast_site_max))

# MANANJARY
mnj_rast_csb_distance <- rast("data/raster/mnj_csb_distance.tif")
mnj_rast_csb_min <- rast("data/raster/mnj_csb_min.tif")
mnj_rast_csb_max <- rast("data/raster/mnj_csb_max.tif")
mnj_rast_site_distance <- rast("data/raster/mnj_site_distance.tif")
mnj_rast_site_min <- rast("data/raster/mnj_site_min.tif")
mnj_rast_site_max <- rast("data/raster/mnj_site_max.tif")

mnj_rast_csb_distance <- terra::aggregate(mnj_rast_csb_distance, fact = 2)
mnj_rast_csb_min <- terra::aggregate(mnj_rast_csb_min, fact = 2)
mnj_rast_csb_max <- terra::aggregate(mnj_rast_csb_max, fact = 2)
mnj_rast_site_distance <- terra::aggregate(mnj_rast_site_distance, fact = 2)
mnj_rast_site_min <- terra::aggregate(mnj_rast_site_min, fact = 2)
mnj_rast_site_max <- terra::aggregate(mnj_rast_site_max, fact = 2)

# Convert once, outside your function
mnj_rast_csb_distance_stars <- st_as_stars(raster::raster(mnj_rast_csb_distance))
mnj_rast_csb_min_stars <- st_as_stars(raster::raster(mnj_rast_csb_min))
mnj_rast_csb_max_stars <- st_as_stars(raster::raster(mnj_rast_csb_max))
mnj_rast_site_distance_stars <- st_as_stars(raster::raster(mnj_rast_site_distance))
mnj_rast_site_min_stars <- st_as_stars(raster::raster(mnj_rast_site_min))
mnj_rast_site_max_stars <- st_as_stars(raster::raster(mnj_rast_site_max))

# NOSY VARIKA
nsv_rast_csb_distance <- rast("data/raster/nsv_csb_distance.tif")
nsv_rast_csb_min <- rast("data/raster/nsv_csb_min.tif")
nsv_rast_csb_max <- rast("data/raster/nsv_csb_max.tif")
nsv_rast_site_distance <- rast("data/raster/nsv_site_distance.tif")
nsv_rast_site_min <- rast("data/raster/nsv_site_min.tif")
nsv_rast_site_max <- rast("data/raster/nsv_site_max.tif")

nsv_rast_csb_distance <- terra::aggregate(nsv_rast_csb_distance, fact = 2)
nsv_rast_csb_min <- terra::aggregate(nsv_rast_csb_min, fact = 2)
nsv_rast_csb_max <- terra::aggregate(nsv_rast_csb_max, fact = 2)
nsv_rast_site_distance <- terra::aggregate(nsv_rast_site_distance, fact = 2)
nsv_rast_site_min <- terra::aggregate(nsv_rast_site_min, fact = 2)
nsv_rast_site_max <- terra::aggregate(nsv_rast_site_max, fact = 2)

# Convert once, outside your function
nsv_rast_csb_distance_stars <- st_as_stars(raster::raster(nsv_rast_csb_distance))
nsv_rast_csb_min_stars <- st_as_stars(raster::raster(nsv_rast_csb_min))
nsv_rast_csb_max_stars <- st_as_stars(raster::raster(nsv_rast_csb_max))
nsv_rast_site_distance_stars <- st_as_stars(raster::raster(nsv_rast_site_distance))
nsv_rast_site_min_stars <- st_as_stars(raster::raster(nsv_rast_site_min))
nsv_rast_site_max_stars <- st_as_stars(raster::raster(nsv_rast_site_max))

server <- function(input, output, session) {
  # user
  rvUser <- reactiveValues(
    user_ip = NULL,
    connection_time = NULL
  )
  # for language
  langue <- reactiveVal("fr")
 
  # store polygon district
  polygons_sf <- NULL

  # store all icons path
  iconGreen <- "img/icons/marker-icon-green.png" 
  iconRed   <- "img/icons/marker-icon-red.png"
  iconSite  <- "img/icons/site.png"
  iconCSB1  <- "img/icons/blue-plus.png"
  iconCSB2  <- "img/icons/red-plus.png"

  # config db
  source("www/config/pg_config.R", local = TRUE) 
  source("www/webcontents/pg_connection.R", local = TRUE) 

  # DB connection
  con <- db_postgis()
  
  source("www/webcontents/stateObserve.R" , local = TRUE)
  source("www/webcontents/server_observeEvents.R" , local = TRUE)
  source("www/webcontents/read_data.R", local = TRUE)
  source("www/webcontents/stateMap.R", local = TRUE)

  # mapStates
  xmin_mapState <- mapStates$defaultFit$xmin
  xmax_mapState <- mapStates$defaultFit$xmax
  ymin_mapState <- mapStates$defaultFit$ymin
  ymax_mapState <- mapStates$defaultFit$ymax
  lngAt <- mapStates$defaultLng
  latAt <- mapStates$defaultLat
  zoomAt <- mapStates$defaultZoom
  boundsMNJ <- mapStates$mnj
  boundsIFN <- mapStates$ifn
  boundsNVR <- mapStates$nvr
  boundsDefault <- mapStates$bounds
  basemmap_mapSate <- mapStates$basemap

  # Reactive value to store the fokontany spatial data
  fokontany_sf <- reactiveVal(NULL)
  fokontany_data <- st_read(con, query = "SELECT fkt, fkt_code, geom FROM admin.fokontany", crs = 4326)
  fokontany_sf(fokontany_data)  

  # all sql
  source("www/sql_file/sql_intersects.R", local = TRUE)

  # declaration menu_11 & menu_12
  source("www/webcontents/menu_11_12_13_filter_declaration.R" , local = TRUE)
  # events menu_11 & menu_12
  source("www/webcontents/menu_11_12_13_events.R" , local = TRUE)

  # menu_11
  source("www/webcontents/menu_11_filter.R", local = TRUE)
  source("www/webcontents/menu_11_events.R" , local = TRUE)
  source("www/webcontents/menu_11_export.R", local = TRUE)
  
  # menu_12
  source("www/webcontents/menu_12_filter.R", local = TRUE)
  source("www/webcontents/menu_12_events.R" , local = TRUE)

  # menu_13
  source("www/webcontents/menu_13_filter.R", local = TRUE)
  source("www/webcontents/menu_13_events.R" , local = TRUE)

  # menu_31
  source("www/webcontents/menu_31_filter.R" , local = TRUE)
  source("www/webcontents/menu_31_events.R" , local = TRUE)
  
  menu_11 <- fluidRow(
    column(
      width = 4,
      style = "margin: 0 !important; padding: 5px !important;",
      uiOutput("blocFiltre")        # renders the 5 boxes from menu_11_filter
    ),
    
    column(
      width = 8,
      style = "margin: 0 !important; padding: 5px !important;",
      box(
        width = 12,
        status = "success",
        leafletOutput("mapLalana", height = "80vh")
      ),
      box(
        width = 12,
        title = "Résultats",
        status = "success",
        solidHeader = TRUE,
        collapsible = TRUE,
        uiOutput("blocExport")
      )
    )
  )
 
  menu_12 <- 
    fluidRow(
      column(
        width = 4,
        style = "margin: 0 !important; padding: 5px !important;",
        box(
          width = 12,
          status = "warning",
          div(
            id = "bloc_filtre_12",
            uiOutput("blocFiltre_12")
          )
        )
      ),

      column(
        width = 8,
        style = "margin: 0 !important; padding: 5px !important;",
          tabBox(
            width = 12,
            tabPanel(
              "Visualisation",
              leafletOutput("mapFiltre", height = "75vh")
            ),
            tabPanel(
              "Table d'informations",
              div(id = "bloc_attributs_12",
                  br(),
                  withSpinner(uiOutput("bloc_attributesTable_12"), type = 6, color = "#3498db", size = 2),
                  tags$hr(style = "border-top: 0.5px solid grey;"),
                  div(
                    style = "
                          display: flex;
                          justify-content: center;
                          gap: 10px;
                          margin-bottom: 5px;
                          width: 100%;
                          z-index: 10;
                        ",
                    
                    downloadButton(
                      "download_csv_menu12",
                      label = "Download CSV",
                      class = "btn-sm btn-success",
                      icon = icon("file-csv")
                    ),
                    
                    downloadButton(
                      "download_excel_menu12",
                      label = "Download Excel",
                      class = "btn-sm btn-success",
                      icon = icon("file-excel")
                    )
                )
              )
            )
          )
        )
  )

  menu_13 <- 
    fluidRow(

      column(
        width = 6,
        style = "margin: 0 !important; padding: 5px !important;",
        box(
          width = 12,
          #title = "LALANA / Distribution",
          status = "warning",
          uiOutput("bloc_attributesFilter_13"),
          hr(),
          div(class = "submenu-button",
              style = "text-align: center;",
              actionButton("menu_13_map_clear", 
                           label = "Nettoyer", 
                           title = "Nettoyer la carte", 
                           icon = icon("trash")),
              actionButton("menu_13_map_trace",
                           label = "Afficher",
                           title = "Afficher sur la carte",
                           icon = icon("sync"),
                           class = "btn-primary")
          )
        ),
        box(
          width = 12,
          title = "Résultat",
          status = "success",
          collapsible = TRUE, 
          class ="bloc_filtre_13_down",
          p(
            class = "submenu-p-note",
            "Pourcentage (%) de la population selon distance/temps vers CSB ou site communautaire."
          ),

          withSpinner(
            uiOutput("bloc_attributesResult_13"),
            type = 6,
            color = "#3498db",
            size = 2
          ),
          hr(),
          div(class = "submenu-button",
              style = "text-align: center;",
              downloadButton( "download_csv_menu13", 
                              label = "CSV", 
                              title = "Télécharger au format csv",
                              class = "btn-success"),
              downloadButton( "download_tif_menu13", 
                              label = "Raster", 
                              title = "Télécharger l'image raster",
                              class = "btn-success")
          ),
        )
      ),
      
      column(
        width = 6,
        style = "margin: 0 !important; padding: 5px !important;",
        box(
          width = 12,
          status = "success",
          p(
            class = "submenu-p-note",
            "Carte des distances et temps de trajet vers CSB et sites communautaires."
          ),
          
          div(
            style = "text-align:right; font-weight:bold;",
            textOutput("title_map_menu_13_text")
          ),
          leafletOutput("mapDistribution", height = "75vh")
        )
      )
  )
  
  # for full menu_31
  menu_21 <- box(
    width = 12,
    status = "warning",
    uiOutput("blocFiltre_menu_31"),
    hr(),
    leafletOutput("mapOptimisation", height = "70vh")
  )
  
  # ======================= render UI Menu dashboardSidebar ============================
  output$sidebar_menu <- renderUI({
    currentMenu <- if (langue() == "fr") {
      sliderMenu
    } else {
      sliderMenu_en
    }

    tagList(
      lapply(seq_along(currentMenu), function(i) {
        menu_name <- names(currentMenu)[i]
        submenu_items <- currentMenu[[i]]
        icon_menu <- iconMenus[i]
        div(
          class = "menu-item",
          div(
            class = "menu-header",
            id = paste0("menu", i),
            tags$img(
              src = paste0("img/icons/", icon_menu),
              class = "menu-icon_left"
            ),

            span(menu_name),
            tags$img(
              src = "img/icons/down.png",
              class = "menu-icon"
            )
          ),

          div(
            class = "submenu-container",
            lapply(seq_along(submenu_items), function(j) {
              div(
                class = "submenu",
                id = paste0("submenu_", i, j),
                `data-label` = submenu_items[j],

                tags$img(
                  src = "img/icons/left.png",
                  class = "submenu-icon"
                ),

                submenu_items[j],
                tags$i(class = "fas fa-check-circle submenu-version-icon-2")
              )
            })
          )
        )
      })
    )
  })

  # ======================= render UI ============================
  output$main_content <- renderUI({

      div(
        id = "main_content_container",
        style = "overflow-y: auto;",
        uiOutput("main_hello"),
        div( id = "main_applications_container", 
             uiOutput("main_applications") )
      )
  })

  output$main_hello <- renderUI({
    menu_content <- switch(
      langue(),

      "fr" = list(
        menu1 = HTML(paste(htmlLalana, collapse = "\n")),
        menu2 = HTML(paste(htmlOptimisation, collapse = "\n"))
      ),

      "en" = list(
        menu1 = HTML(paste(htmlLalana_en, collapse = "\n")),
        menu2 = HTML(paste(htmlOptimisation_en, collapse = "\n"))
      )
    )

    selected <- activeMenu()

    content <- if (is.null(selected)) {
      menu_content$menu1
    } else {
      menu_content[[selected]]
    }

    content

  })

  output$main_applications <- renderUI({
    req(activeSubmenu())  # ensures valid state
    content <- switch(
      activeSubmenu(),

      "submenu_11" = menu_11,
      "submenu_12" = menu_12,
      "submenu_13" = menu_13,
      "submenu_21" = menu_21,

      NULL
    )

    if (is.null(content)) {
      return(
        box(
          width = 12,
          status = "warning",
          solidHeader = TRUE,
          "No module selected"
        )
      )
    }

    content

  })
 
}


