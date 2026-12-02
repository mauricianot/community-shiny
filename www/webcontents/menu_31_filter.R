# LALANA > Distribution UI (submenu-1-2)
menu_31_filter <- 
  
  fluidRow(
    
    column(
      width = 4,
      selectInput(inputId = "menu_31_dis", 
                  label = "District:", 
                  choices = districts, selected = "")
    ),
    
    column(
      width = 4,
      selectInput("menu_31_com", "Commune:",  
                  choices = c(" " = ""), selected = "")
      
    ),
    
    column(
      width = 4,
      selectInput("menu_31_fkt", "Fokontany:",  
                  choices = c(" " = ""), selected = "")
    ),

    hr(),
    column(
      width = 12,
      style = "text-align: center;",
      actionButton(
        "menu_31_map_clear",
        label = "Nettoyer",
        title = "Nettoyer la carte", 
        icon = icon("trash")    
      ), 
      actionButton(
        "download_menu31", 
        label = "Préparer les données", 
        title = "Télécharger au format csv, geopack", 
        icon = icon("download"),
        class = "btn-primary"
      ),
      shinyjs::disabled(
        actionButton("download_data_zip", 
                     "Télécharger les données (ZIP)", 
                     icon = icon("download"),
                     class = "btn-success")
      ),
      downloadButton("download_data_zip_handler", 
                     style = "display:none;",
                     class = "btn-success"),
      
      tags$script(HTML("
        Shiny.addCustomMessageHandler('triggerDownload', function(message) {
          document.getElementById(message.id).click();
        });
      "))
    )
  )
