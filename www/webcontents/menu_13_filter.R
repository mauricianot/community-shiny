# LALANA > Distribution UI (submenu-13)

menu_13_filter <- 
  fluidRow(
    
    column(
      width = 6,
      selectInput("menu_13_dis", "District:", 
                  choices = districts, selected = "" ),
      selectInput( "menu_13_info_geo", "Info géographique", 
                   choices = informations_geographiques, selected = "" ),
      selectInput( "menu_13_limite_admin", "Limite admin", 
                   choices = admin_choices, selected = "" )
    ),
    
    column(
      width = 6,
      selectInput("menu_13_typefs", "Position de départ", 
                  choices = type_fs_choices, selected = "" ),
      selectInput("menu_13_precipitation",  "Précipitation", 
                  choices = precipitation_choices, selected = ""),
      selectInput( "menu_13_list_admin", "Commune", 
                   choices = c(" " = ""), selected = "" )
      
    )
  )