library(shiny)
library(shinydashboard)
library(shinyjs)
library(leaflet)
library(shinycssloaders)
library(dplyr)

source("www/webcontents/ui_contenus.R")

ui <- dashboardPage(
  title = "Pivot Science",   # <- browser tab name

  dashboardHeader(
    
    titleWidth = 320,

    title = tags$a(
        href = "https://research.pivot-dashboard.org/",
        target = "_blank",
        tags$img(
          src = "img/logoPivotScience.png",
          height = "40px"
        )
    ),

    tags$li(a(href = 'http://pivotworks.org',
              img(src = 'img/logoPivot.png',
                  title = "PIVOT", height = "40px"), target="_blank",
              style = "padding:5px;"),
            class = "dropdown", id="logoPivot"),
    tags$li(a(href = 'https://en.ird.fr/',
              img(src = 'img/logoIRD.png',
                  title = "IRD", height = "40px"), target="_blank",
              style = "padding:5px;"),
            class = "dropdown", id="logoIrd"),
    tags$li(a(href = 'https://hms.harvard.edu/',
              img(src = 'img/logoHarvard.svg',
                  title = "Harvard Medical School", height = "40px"), target="_blank",
              style = "padding:5px;"),
            class = "dropdown", id="logoHarvard"),
    tags$li(a(href = 'https://www.instat.mg/',
              img(src = 'img/logoINSTAT.png',
                  title = "Instat Madagascar", height = "40px"), target="_blank",
              style = "padding:5px; margin-left:5px; margin-right:5px;"),
            class = "dropdown", id="logoInstat"),
    
    # Right: Language selector
    tags$li(
      class = "dropdown",
      style = "padding:5px;",
      height = "40px",
      actionButton(
        "toggle_lang",
        HTML("🇫🇷"),
        title = "FR / EN"#,
        #class = "lang-btn"
      )
    )
  ),

  dashboardSidebar(
    width = 320,
    tags$div(
      #class = "sidebar-custom",
      #id = "sidebarMenu",
      id = "tabs",
      uiOutput("sidebar_menu")
      #uiOutput("sidebar_menu"),

      # div(
      #   class = "sidebar-bottom",
      #    actionButton(
      #     "toggleBtn",
      #     NULL,
      #     icon = icon("info-circle"),
      #     class = "btn-info-custom"
      #   ),
      # 
      #    # Author info at the bottom
      #   div(class = "author", id = "authorDiv",
      #     HTML(
      #       'Pour informations:  <br>
      #       <a href="https://www.linkedin.com/in/andres-garchitorena-12907715/" target="_blank" class="author-link" title=" Andres GARCHITORENA">Andres</a> - 
      #       <a href="https://www.linkedin.com/in/mauricianot/" target="_blank" class="author-link" title="Mauricianot ANDRIAMIHAJA">Mauricianot</a> - 
      #       <a href="http://mvevans89.github.io/" target="_blank" class="author-link" title ="Michelle EVANS">Michelle</a> <br>
      #       <small>Mettre à jour (v.2.0) par 
      #       <a href="https://www.linkedin.com/in/rahoilijaona-bienvenue-366043169/" target="_blank" class="author-link" title="RAHOILIJAONA Bienvenue">Bienvenue</a></small>'
      #     )
      #   )
      # )
     
    )
  ),

  dashboardBody(
    useShinyjs(),
    # Supprimer la marge par défaut pour utiliser toute la largeur de l'écran
    tags$head(
      tags$style(HTML("
      .container-fluid {
        padding-left: 0px !important;
        padding-right: 0px !important;
      }
    "))
    ),
    tags$head(
      tags$link(rel = "stylesheet", href = "css/style.css"),
      tags$link(rel = "stylesheet", href = "css/main.css"),
      tags$link(rel = "stylesheet", href = "css/hello.css"),
      #tags$link(rel = "stylesheet", href = "css/filters.css"),
      #tags$link(rel = "stylesheet", href = "css/filter_11.css"),
      tags$link(rel = "stylesheet", href = "css/filter_12.css"),
      tags$link(rel = "stylesheet", href = "css/filter_13.css"),
      tags$link(rel = "shortcut icon", type = "text/css", href = "img/favicon.ico"),
      tags$script(src = "js/script.js")
    ),
    
    tags$input(type = "hidden", id = "activeSubmenuOpen", value = "submenu_closed"),
    tags$input(type = "hidden", id = "activeSubmenuSelected", value = "NULL"),

    withSpinner(
      uiOutput("main_content"),
      type = 1,
      color = "#0f85bb",
      size = 0.5
    )
  )
)