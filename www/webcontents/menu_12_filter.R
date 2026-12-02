# LALANA > Estimation d'itineraires UI (submenu-1-2)
menu_12_filter <- 
  div(class = "bloc_filtre-container",
      style = "max-height: 90vh; overflow-y: auto; overflow-x: hidden; padding-right: 0px;",
    h4(id="menu_12_h4_title", "Filtrer par distance et temps de parcours"),
    # District 
    p(id="menu_12_note_p01", "Veuillez choisir un district :"),
    selectInput(
      inputId = "menu_12_dis",
      label = "District",
      choices = districts,
      selected = ""
    ),
  
    div(id = "menu_12_bloc-typefs",
      selectInput("menu_12_typefs", "Position de départ", choices = type_fs_choices, selected = "")
    ),
      
    div(id ="menu_12_zone_com",
      selectInput(inputId = "menu_12_com", "Commune", choices = c(" " = ""), selected = "")
    ),
     
    # bloc fs
    div(id = "menu_12_bloc-fs", class = "fs-menu_12-container",
        div(class = "label-button-row",
            div(class = "fs-label", "Nom de formation Sanitaire:"),
            div(class = "fs-button", 
              actionButton(
                "fs_menu_12_on_map", 
                label = "",
                title = "Afficher sur la carte", 
                icon = icon("map"),     
                class = "small-button"
              ),
            )
        ),
        div(class = "selectInput-container",
            selectInput("menu_12_nom_fs", NULL, choices = c(" " = ""), selected = "")
        )
    ),
    
    # bloc administration
    div(id ="menu_12_zone_site_communautaire",
      selectInput(inputId = "menu_12_site_communautaire", "Site commmunautaire", choices = c(" " = ""), selected = "")
    ),
  
    # filtre
    div(id ="menu_12_zone_info_geo",
      selectInput(inputId = "menu_12_info_geo", "Information géographique", choices = informations_geographiques, selected = "")
    ),
  
    div(id ="menu_12_zone_distances_value",
      selectInput(inputId = "menu_12_distances_value", "Distances de parcours", choices = distances_value, selected = "", multiple = TRUE)
    ),
  
    div(id ="menu_12_zone_temps_value",
      selectInput(inputId = "menu_12_temps_value", "Temps de parcours", choices = temps_value, selected = "", multiple = TRUE)
    ), 
     
  
    div(class = "submenu-button",
        style = "text-align: center;",
      actionButton(
        "menu_12_map_clear", 
        label = "Nettoyer",
        title = "Nettoyer la carte", 
        icon = icon("trash"),     
        class = "btn-action"  
      ),
      
      actionButton(
        "menu_12_map_trace", 
        label = "Afficher",
        title = "Afficher sur la carte", 
        icon = icon("sync"), #route
        class = "btn-success"   
      )
    )
)
