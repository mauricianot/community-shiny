
# LALANA > Estimation d'itineraires : export block (submenu-1-1)
# The box() lives here, so in server.R render it with a plain uiOutput("blocExport")
# (no outer box around it, to avoid a box inside a box).
# All IDs are unchanged.

menu_11_export <- 
  div(
    class = "submenu-container-export",
    id = "infos_route_container",
    style = "text-align: center;",
    
    htmlOutput("infos_route"),
    hr(),
    
    p(style = "text-align: center;", 
      class = "submenu-export-format", 
      "Document sous format"),
    
    # --- EXPORT BLOCK ---
    div(
      class = "submenu-export-bloc",
      radioButtons(
        "export_format", NULL,
        choices = c("PDF" = "pdf", "HTML" = "html", "Word" = "docx"),
        selected = "html",
        inline = TRUE
      ),
      div(
        id = "downloadMapWrapper",
        title = "Exporter avec la carte ou non",
        checkboxInput("downloadMap", "Carte", value = TRUE)
      ),
      downloadButton("downloadReport", "Exporter", class = "btn-success")
    )
    # --- END EXPORT BLOCK ---
  )
