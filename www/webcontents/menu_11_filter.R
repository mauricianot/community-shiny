# LALANA > Estimation d'itineraires UI (submenu-1-1)
# menu_11_filter <- function(lang_val) 
menu_11_filter <- 
  box(
    width = 12,
    status = "warning",
    div(class = "bloc_filtre-container",
        style = "max-height: 90vh; overflow-y: auto; overflow-x: hidden; padding-right: 0px;",

        selectInput("vitesse", "Vitesse", choices = vitesse_choices, selected = "Normale"),
    
        # Instruction text
        p(id = "menu_11_note_p02", "Veuillez choisir un district"),
    
        # District
        selectInput(
          inputId = "menu_11_dis",
          label = "District",
          choices = districts,
          selected = ""
        ),
    
        p(id = "menu_11_note_p03", class = "submenu-p-note",
          "Veuillez cocher 'Marqueurs' si le point de départ et d'arrivée sont inconnus"),
    
        checkboxInput("marqueurs", "Marqueurs", value = FALSE),
    
        # if marqueurs checked
        div(id = "marker_group",
            h5(id = "menu_11_h5_title", "Entrer Points"),
            # Position A
            fluidRow(
              column(width = 10,
                    h5("Position A:",
                        span(class = "color-swatch-a", style = "background-color:rgb(105, 202, 60);"))
              ),
              column(width = 2, actionButton("remove_pt_a", label = NULL, icon = icon("times-circle"), class = "btn-xs", title = "Enlever ce point sur la carte"))
            ),
            shinyjs::hidden(
            div(id = "bloc-position_a", class = "overflow-y-text-output",
                verbatimTextOutput("position_a")
            )),
    
            # Position B
            fluidRow(
                column(width = 10,
                    h5("Position B:",
                        span(class = "color-swatch-b", style = "background-color:rgb(218, 61, 50);")) # Coral / Orange
              ),
              column(width = 2, actionButton("remove_pt_b", label = NULL, icon = icon("times-circle"), class = "btn-xs", title = "Enlever ce point sur la carte"))
            ),
            shinyjs::hidden(
            div(id = "bloc-position_b", class = "overflow-y-text-output",
                verbatimTextOutput("position_b")
            )),
        ),
    
        # group depart
        div(id = "depart_group",
          p(id = "menu_11_note_p04", class = "submenu-p-note",
            "Veuillez choisir un point de départ (Formation sanitaire/Village - Commune/Fokontany)"),
          selectInput("depart", "Type de point de départ", choices = depart_choices, selected = ""),
    
          hidden(
            # bloc administration
            div(id ="menu_11_zone_com_depart",
              selectInput(inputId = "menu_11_com_depart", "Commune", choices = c(" " = ""), selected = "")
            ),
            div(id ="menu_11_zone_fkt_depart",
              selectInput(inputId = "menu_11_fkt_depart", "Fokontany", choices = c(" " = ""), selected = "")
            ),
            div(id ="menu_11_zone_loc_depart",
              selectInput(inputId = "menu_11_loc_depart", "Village", choices = c(" " = ""), selected = "")
            ),
    
            # Main layout fs
            div(id = "bloc-fs-depart", class = "fs-menu11-container",
                div(class = "label-button-row",
                    div(class = "fs-label", "Formation Sanitaire:"),
                    div(class = "fs-button",
                      actionButton(
                        "fs_depart_on_map",
                        label = "",
                        title = "Afficher sur la carte",
                        icon = icon("map"),
                        class = "small-button"
                      ),
                    )
                ),
                div(class = "selectInput-container",
                  selectInput("nom_fs_depart", NULL, choices = c(" " = ""), selected = "")
                )
            )
          )
    
        ), # end of group depart
    
        # group arrive
        div(id = "arrivee_group",
          p(id = "menu_11_note_p05", class = "submenu-p-note",
            "Veuillez choisir un point d'arrivée (Formation sanitaire/Village - Commune/Fokontany)"),
          selectInput("arrivee", "Type de point d'arrivée", choices = arrivee_choices, selected = ""),
    
          hidden(
            # bloc administration
            div(id ="menu_11_zone_com_arrive",
              selectInput(inputId = "menu_11_com_arrive", "Commune", choices = c(" " = ""), selected = "")
            ),
            div(id ="menu_11_zone_fkt_arrive",
              selectInput(inputId = "menu_11_fkt_arrive", "Fokontany", choices = c(" " = ""), selected = "")
            ),
            div(id ="menu_11_zone_loc_arrive",
              selectInput(inputId = "menu_11_loc_arrive", "Village", choices = c(" " = ""), selected = "")
            ),
    
            # Main layout fs
            div(id = "bloc-fs-arrive", class = "fs-menu11-container",
                div(class = "label-button-row",
                    div(class = "fs-label", "Formation Sanitaire:"),
                    div(class = "fs-button",
                      actionButton(
                        "fs_arrive_on_map",
                        label = "",
                        title = "Afficher sur la carte",
                        icon = icon("map"),
                        class = "small-button"
                      )
                    )
                ),
                div(class = "selectInput-container",
                  selectInput("nom_fs_arrive", NULL, choices = c(" " = ""), selected = "")
                )
            )
          )
        ), # end of arrive
        
        p(id = "menu_11_note_p01", class = "submenu-p-note",
          "Note: l'estimation ne peut se faire qu'à l'intérieur de la limite de trois  districts (Ifanadiana -Nosy Varika, Mananjary)"),
        
        # class = "btn-action"
        div(class = "submenu-button",
            style = "text-align: center;",
            actionButton(
              "menu_11_map_clear", 
              label = "Nettoyer",
              title = "Nettoyer la carte", 
              icon = icon("trash"),     
              class = "btn-default"  
            ),
            
            actionButtonStyled("menu_11_map_trace", 
                               label = "Calculer",
                               title = "Calculer l’itinéraire",
                               icon = icon("hourglass-end"), 
                               class = "btn-primary"),
            actionButton("menu_11_map_export", 
                         label = "Exporter",
                         title = "Exporter le résultat",
                         icon = icon("download"), 
                         class = "btn-success")
        )
    )
  )
#}
 