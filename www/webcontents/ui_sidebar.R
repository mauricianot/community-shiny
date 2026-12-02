  
  output$sidebar_panel <- renderUI({
    menus <- if (langue() == "fr") sliderMenu else sliderMenu_en
    div(class = "sidebar",
        id = "sidebarMenu",
        lapply(seq_along(menus), function(i) {
        menu_name <- names(menus)[i]
        submenu_items <- menus[[i]]
        icon_menu_name <- names(iconMenus)[i]
        icon_menu <- iconMenus[i]

        div(class = "menu-item",
            div(class = "menu-header",
                id = paste0("menu", i),
                tags$img(src = paste0("img/icons/", icon_menu) , class = "menu-icon_left", id = paste0("icon_left", icon_menu_name)),
                menu_name,
                tags$img(src = "img/icons/down.png", class = "menu-icon", id = paste0("icon", i))
            ),
            div(class = "submenu-container",
            lapply(seq_along(submenu_items), function(j) {
                submenu_id <- paste0("submenu_", i, j)
                submenu_label <- submenu_items[j]
                div(class = "submenu",
                id = submenu_id,
                `data-label` = submenu_label,
                title = "Nouvelle version",  
                tags$img(src = "img/icons/left.png", class = "submenu-icon"), submenu_label,  
                tags$i(class = "fas fa-check-circle submenu-version-icon-2")
                )
            })
            )
        )
        }),
        actionButton("toggleBtn", label = NULL, icon = icon("info-circle"), 
        title = "Information technique", 
        class = "btn-info", 
        style = "position: fixed; bottom: -2px; left: 10px; 
                    width: 30px; height: 30px; 
                    padding: 0; 
                    background-color: transparent; 
                    border: none; 
                    display: flex; 
                    justify-content: center; 
                    align-items: center; 
                    border-radius: 50%;
                    font-size: 14px;
                    z-index: 10;"
        ),
        # Author info at the bottom
        div(class = "author", id = "authorDiv", style ="margin-top: auto;",
        HTML(
            'Pour informations:  <br>
            <a href="https://www.linkedin.com/in/andres-garchitorena-12907715/" target="_blank" class="author-link" title=" Andres GARCHITORENA">Andres</a> - 
            <a href="https://www.linkedin.com/in/mauricianot/" target="_blank" class="author-link" title="Mauricianot ANDRIAMIHAJA">Mauricianot</a> - 
            <a href="http://mvevans89.github.io/" target="_blank" class="author-link" title ="Michelle EVANS">Michelle</a> <br>
            <small>Mettre à jour (v.2.0) par 
            <a href="https://www.linkedin.com/in/rahoilijaona-bienvenue-366043169/" target="_blank" class="author-link" title="RAHOILIJAONA Bienvenue">Bienvenue</a></small>'
        )
        )
    )
})