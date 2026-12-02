# ============================
# Reactive states
# ============================

activeMenu <- reactiveVal(NULL)
activeSubmenu <- reactiveVal(NULL)

# Map initialization flag
map_ready <- reactiveVal(FALSE)

# ============================
# Menu / Submenu events
# ============================
observe({
  # Menu labels depend on the current language
  menus <- if (langue() == "fr") {
    sliderMenu
  } else {
    sliderMenu_en
  }

  # -------- Menu click --------
  for (i in seq_along(menus)) {
    local({
      menu_id <- paste0("menu", i)
      shinyjs::onclick(menu_id, {
        activeMenu(menu_id)
        activeSubmenu(NULL)
      })
    })
  }


  # -------- Submenu click --------
  for (i in seq_along(menus)) {
    submenu_items <- menus[[i]]
    for (j in seq_along(submenu_items)) {
      local({
        submenu_id <- paste0("submenu_", i, j)
        shinyjs::onclick(submenu_id, {
          shinyjs::hide("main_hello")
          ## DO NOT call toggle_lang_elem() here
          ## The language is already managed by input$toggle_lang
          activeSubmenu(submenu_id)
          activeMenu(NULL)
        })
      })
    }
  }
})


# ============================
# User information
# ============================

observe({
  rvUser$connection_time <- format(
    Sys.time(),
    "%Y-%m-%d %H:%M:%S"
  )

  ip <- session$request$REMOTE_ADDR
  if (is.null(ip) || ip == "") {
    rvUser$user_ip <- "Could not determine IP"
  } else {
    rvUser$user_ip <- ip
  }
})


# ============================
# Visibility
# ============================

observe({
  if (is.null(activeMenu())) {
    shinyjs::hide("main_hello")
  } else {
    shinyjs::show("main_hello")
  }

  if (is.null(activeSubmenu())) {
    shinyjs::hide("main_applications")
  } else {
    shinyjs::show("main_applications")
  }
})


# ============================
# Map ready
# ============================

observe({
  invalidateLater(1000, session)
  if (!map_ready()) {
    map_ready(TRUE)
  }
})