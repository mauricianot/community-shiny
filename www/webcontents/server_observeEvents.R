# Toggle the visibility of the 'author' div when the button is clicked
observeEvent(input$toggleBtn, {
    toggle <- ifelse(is.null(input$toggleBtn), FALSE, input$toggleBtn %% 2 == 1)
    if (toggle) {
        shinyjs::show("authorDiv") 
    } else {
        shinyjs::hide("authorDiv") 
    }
})
# raha misafidy langue
observeEvent(input$toggle_lang, {
    # Switch language
    new_lang <- ifelse(langue() == "fr", "en", "fr")
    # store in reacValue
    langue(new_lang)
       
    # Update button label to show flag
    new_label <- ifelse(new_lang == "fr", "🇫🇷", "🇬🇧")
    updateActionButton(session, "toggle_lang", label = HTML(new_label))

    # ================ Sauvegarder dans localStorage
    runjs(sprintf("localStorage.setItem('app_lang', '%s');", new_lang))
    
    # switch element
    toggle_lang_elem(new_lang)
})

# ---- Helper: get translations by postgresql ----
get_translation <- function(item_parent, item_key, item_html_tags, lang = "fr", default = NULL) {
  sql_langue <- glue("SELECT * 
    FROM custom.translations
     WHERE item_parent = '{item_parent}' AND 
         item_key = '{item_key}' AND 
         item_html_tags = '{item_html_tags}'
     LIMIT 1
    ")
    
  res <- dbGetQuery(con, sql_langue)
  # -- for list key value (c(xx:yy))
  if(nrow(res) == 0) {
      return(if (!is.null(default)) default else "")
  }
  
  lang_col <- ifelse(lang == "fr", "lang_fr", "lang_en")
  val <- res[[lang_col]]
  
  if(res$item_element == "multiple") {
      # convert comma-separated "Label:key" into named vector
      items <- strsplit(val, ",")[[1]]
      names <- sapply(strsplit(items, ":"), `[[`, 1)
      values <- sapply(strsplit(items, ":"), `[[`, 2)
      return(setNames(values, names))
  } else {
      return(val)
  }
}

toggle_lang_elem  <- function(new_lang){
    # ---- elem in UI
    # selectInput choice single
    updateSelectInput(session, "vitesse", 
      label = get_translation("menu_11", "vitesse", "label", new_lang),
      choices = get_translation("menu_11", "vitesse", "selectInput", new_lang),
      selected = names(get_translation("menu_11", "vitesse", "selectInput", new_lang))[1]
    )

    choices_depart <- get_translation("menu_11", "depart", "selectInput", new_lang)
    choices_arrive <- get_translation("menu_11", "arrivee", "selectInput", new_lang)
    choices_menu_12_typefs <- get_translation("menu_12", "menu_12_typefs", "selectInput", new_lang)
    choices_menu_12_info_geo <- get_translation("menu_12", "menu_12_info_geo", "selectInput", new_lang)
    choices_menu_13_typefs <- get_translation("menu_13", "menu_13_typefs", "selectInput", new_lang)
    choices_menu_13_info_geo <- get_translation("menu_13", "menu_13_info_geo", "selectInput", new_lang)
    choices_menu_13_precipitation <- get_translation("menu_13", "menu_13_precipitation", "selectInput", new_lang)
    choices_arrive <- c(" " = "", choices_arrive)
    choices_depart <- c(" " = "", choices_depart)
    choices_menu_12_typefs <- c(" " = "", choices_menu_12_typefs)
    choices_menu_12_info_geo <- c(" " = "", choices_menu_12_info_geo)
    choices_menu_13_typefs <- c(" " = "", choices_menu_13_typefs)
    choices_menu_13_info_geo <- c(" " = "", choices_menu_13_info_geo)
    choices_menu_13_precipitation <- c(" " = "", choices_menu_13_precipitation)

    updateSelectInput(session, "depart", 
      label = get_translation("menu_11", "depart", "label", new_lang),
      choices = choices_depart,
      selected = ""
    )
   
    updateSelectInput(session, "arrivee", 
      label = get_translation("menu_11", "arrivee", "label", new_lang),
      choices = choices_arrive,
      selected = ""
    )

    updateSelectInput(session, "menu_12_typefs", 
      label = get_translation("menu_12", "menu_12_typefs", "label", new_lang),
      choices = choices_menu_12_typefs,
      selected = ""
    )
    updateSelectInput(session, "menu_12_info_geo", 
      label = get_translation("menu_12", "menu_12_info_geo", "label", new_lang),
      choices = choices_menu_12_info_geo,
      selected = ""
    )

    updateSelectInput(session, "menu_13_typefs", 
      label = get_translation("menu_13", "menu_13_typefs", "label", new_lang),
      choices = choices_menu_13_typefs,
      selected = ""
     )
    updateSelectInput(session, "menu_13_info_geo", 
      label = get_translation("menu_13", "menu_13_info_geo", "label", new_lang),
      choices = choices_menu_13_info_geo,
      selected = ""
    )

    updateSelectInput(session, "menu_13_precipitation", 
      label = get_translation("menu_13", "menu_13_precipitation", "label", new_lang),
      choices = choices_menu_13_precipitation,
      selected = ""
    )
   
    updateSelectInput(session, "menu_12_distances_value", label = get_translation("menu_12", "menu_12_distances_value", "label", new_lang))
    updateSelectInput(session, "menu_12_temps_value", label = get_translation("menu_12", "menu_12_temps_value", "label", new_lang))
    updateSelectInput(session, "menu_13_precipitation", label = get_translation("menu_13", "menu_13_precipitation", "label", new_lang))
    updateSelectInput(session, "menu_13_limite_admin", label = get_translation("menu_13", "menu_13_limite_admin", "label", new_lang))

    # ---------======================= menu_11
    # h3, h5
    menu_11_h3_title_txt <- get_translation("menu_11", "menu_11_h3_title", "h_tags", new_lang)
    menu_11_h5_title_txt <- get_translation("menu_11", "menu_11_h5_title", "h_tags", new_lang)
    
    #  p
    menu_11_note_p01_txt <- get_translation("menu_11", "menu_11_note_p01", "p", new_lang)
    menu_11_note_p02_txt <- get_translation("menu_11", "menu_11_note_p02", "p", new_lang)
    menu_11_note_p03_txt <- get_translation("menu_11", "menu_11_note_p03", "p", new_lang)
    menu_11_note_p04_txt <- get_translation("menu_11", "menu_11_note_p04", "p", new_lang)
    menu_11_note_p05_txt <- get_translation("menu_11", "menu_11_note_p05", "p", new_lang)

    # set innerHTML
    html("menu_11_h3_title", menu_11_h3_title_txt)
    html("menu_11_h5_title", menu_11_h5_title_txt)
    html("menu_11_note_p01", menu_11_note_p01_txt)
    html("menu_11_note_p02", menu_11_note_p02_txt)
    html("menu_11_note_p03", menu_11_note_p03_txt)
    html("menu_11_note_p04", menu_11_note_p04_txt)
    html("menu_11_note_p05", menu_11_note_p05_txt)
    
    #checkboxInput
    updateCheckboxInput(session, "marqueurs", label = get_translation("menu_11", "marqueurs", "label", new_lang))  
    
    #button
    menu_11_map_trace_txt <- get_translation("menu_11", "menu_11_map_trace", "label", new_lang)
    menu_11_map_trace_title <- get_translation("menu_11", "menu_11_map_trace", "title", new_lang)
    
    menu_11_map_clear_txt <- get_translation("menu_11", "menu_11_map_clear", "label", new_lang)
    menu_11_map_clear_title <- get_translation("menu_11", "menu_11_map_clear", "title", new_lang)

    menu_11_map_export_txt <- get_translation("menu_11", "menu_11_map_export", "label", new_lang)
    menu_11_map_export_title <- get_translation("menu_11", "menu_11_map_export", "title", new_lang)

    updateActionButton(session, "menu_11_map_trace", label = HTML(menu_11_map_trace_txt))
    updateActionButton(session, "menu_11_map_clear", label = HTML(menu_11_map_clear_txt))
    updateActionButton(session, "menu_11_map_export", label = HTML(menu_11_map_export_txt))

    runjs(sprintf("$('#%s').attr('title', '%s')", "menu_11_map_trace", menu_11_map_trace_title))
    runjs(sprintf("$('#%s').attr('title', '%s')", "menu_11_map_clear", menu_11_map_clear_title))
    runjs(sprintf("$('#%s').attr('title', '%s')", "menu_11_map_export", menu_11_map_export_title))
    
    # ---------======================= menu_12
    menu_12_h3_title_txt <- get_translation("menu_12", "menu_12_h3_title", "h_tags", new_lang)
    menu_12_h4_title_txt <- get_translation("menu_12", "menu_12_h4_title", "h_tags", new_lang)
    menu_12_note_p01_txt <- get_translation("menu_12", "menu_12_note_p01", "p", new_lang)

    html("menu_12_h3_title", menu_12_h3_title_txt)
    html("menu_12_h4_title", menu_12_h4_title_txt)
    html("menu_12_note_p01", menu_12_note_p01_txt)

    #button
    menu_12_map_trace_txt <- get_translation("menu_12", "menu_12_map_trace", "label", new_lang)
    menu_12_map_trace_title <- get_translation("menu_12", "menu_12_map_trace", "title", new_lang)
    
    menu_12_map_clear_txt <- get_translation("menu_12", "menu_12_map_clear", "label", new_lang)
    menu_12_map_clear_title <- get_translation("menu_12", "menu_12_map_clear", "title", new_lang)

    updateActionButton(session, "menu_12_map_trace", label = HTML(menu_12_map_trace_txt))
    updateActionButton(session, "menu_12_map_clear", label = HTML(menu_12_map_clear_txt))

    runjs(sprintf("$('#%s').attr('title', '%s')", "menu_12_map_trace", menu_12_map_trace_title))
    runjs(sprintf("$('#%s').attr('title', '%s')", "menu_12_map_clear", menu_12_map_clear_title))
    

    # ---------======================= menu_13
    #button
    menu_13_map_trace_txt <- get_translation("menu_13", "menu_13_map_trace", "label", new_lang)
    menu_13_map_trace_title <- get_translation("menu_13", "menu_13_map_trace", "title", new_lang)
    
    menu_13_map_clear_txt <- get_translation("menu_13", "menu_13_map_clear", "label", new_lang)
    menu_13_map_clear_title <- get_translation("menu_13", "menu_13_map_clear", "title", new_lang)

    download_tif_menu13_title <- get_translation("menu_13", "download_tif_menu13", "title", new_lang)

    updateActionButton(session, "menu_13_map_trace", label = HTML(menu_13_map_trace_txt))
    updateActionButton(session, "menu_13_map_clear", label = HTML(menu_13_map_clear_txt))

    runjs(sprintf("$('#%s').attr('title', '%s')", "menu_13_map_trace", menu_13_map_trace_title))
    runjs(sprintf("$('#%s').attr('title', '%s')", "menu_13_map_clear", menu_13_map_clear_title))
    runjs(sprintf("$('#%s').attr('title', '%s')", "download_tif_menu13", download_tif_menu13_title))

    menu_13_note_p01_txt <- get_translation("menu_13", "menu_13_note_p01", "p", new_lang)
    menu_13_note_p02_txt <- get_translation("menu_13", "menu_13_note_p02", "p", new_lang)
    html("menu_13_note_p01", menu_13_note_p01_txt)
    html("menu_13_note_p02", menu_13_note_p02_txt)
   
    # ---------======================= menu_31
    menu_31_h3_title_txt <- get_translation("menu_31", "menu_31_h3_title", "h_tags", new_lang)
    html("menu_31_h3_title", menu_31_h3_title_txt)
    #button
    menu_31_map_clear_txt <- get_translation("menu_31", "menu_31_map_clear", "label", new_lang)
    menu_31_map_clear_title <- get_translation("menu_31", "menu_31_map_clear", "title", new_lang)
    
    download_menu31_txt <- get_translation("menu_31", "download_menu31", "label", new_lang)
    download_menu31_title <- get_translation("menu_31", "download_menu31", "title", new_lang)

    updateActionButton(session, "menu_31_map_clear", label = HTML(menu_31_map_clear_txt))
    updateActionButton(session, "download_menu31", label = HTML(download_menu31_txt))

    runjs(sprintf("$('#%s').attr('title', '%s')", "menu_31_map_clear", menu_31_map_clear_title))
    runjs(sprintf("$('#%s').attr('title', '%s')", "download_menu31", download_menu31_title))

}

#try for submenu
#observe({
#  if (langue() == "fr") {
#    toggle_lang_elem("fr")
#  } else {
#    toggle_lang_elem("en")
#  }
#})


# --================================ LocalStorage =======================
# Charger la langue au démarrage
# Toujours côté server (au lancement de l’app), lire localStorage avec shinyjs :
observe({
  runjs("
    var savedLang = localStorage.getItem('app_lang');
    if(savedLang){
      Shiny.setInputValue('saved_lang', savedLang);
    }
  ")
})

observeEvent(input$saved_lang, {
  langue(input$saved_lang)
  new_label <- ifelse(input$saved_lang == "fr", "🇫🇷", "🇬🇧")
  updateActionButton(session, "toggle_lang", label = HTML(new_label))
  toggle_lang_elem(input$saved_lang)

  # Réapplique les traductions sauvegardées
  runjs(sprintf("
    var els = document.querySelectorAll('.submenu-p-note, .submenu-title, h3');
    els.forEach(function(el){
      var val = localStorage.getItem(el.id + '_%s');
      if(val){ el.innerHTML = val; }
    });
  ", input$saved_lang))
})

# Rechargement au changement de menu
# Quand on change de menu (ex. submenu_11 → submenu_12), ajoute ceci dans ton observeEvent(activeSubmenu(), { … }) :
observeEvent(activeSubmenu(), {
  # relire la langue
  current_lang <- langue()
  
  # récupérer tous les éléments du menu actif et les réappliquer
  runjs(sprintf("
    var els = document.querySelectorAll('.submenu-p-note, .submenu-title, h3');
    els.forEach(function(el){
      var val = localStorage.getItem(el.id + '_%s');
      if(val){ el.innerHTML = val; }
    });
  ", current_lang))
})
