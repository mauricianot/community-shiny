# for menu slider
# icons remain same
#iconMenus <- c("icon_lalana.png", "icon_optimisation.png")
#names(iconMenus) <- c("lalana", "optimisation")

# _in inti ui.R
sliderMenu <- list(
  "LALANA" = c("Estimation d'itineraires", "Filtre géographique", "Distribution"),
  "Optimisation communautaire"  = c("Emplacement des sites optimaux")
)


sliderMenu_en <- list(
"LALANA" = c("Route Estimation", "Geographic Filter", "Distribution"),
"Community Optimization" = c("Optimal Site Locations")
)

iconMenus <- list("lalana" ="icon_lalana.png", 
  "hope" = "icon_hope.png",
  "optimisation" = "icon_optimisation.png",
  "planing" = "icon_planing.png"
)


# -- others menu
sliderMenu_full <- list(
  "LALANA" = c("Estimation d'itineraires", "Filtre géographique", "Distribution"),
  "Tableau de bord I-HOPE" = c("Visualisation d'indicateurs cohorte"),
  "Optimisation communautaire"  = c("Emplacement des sites optimaux"),
  "Planning ressoources communautaire" = c("Recensements et campagne", 
                                           "Prise en charge domicile", 
                                           "Visites à domicile")
)

sliderMenu_24 <- c(
  "submenu_21" = "Visualisation d'indicateurs cohorte",
  "submenu_41" = "Recensements et campagne de distribution de masse", 
  "submenu_42" = "Prise en charge domicile soint communautaires proactifs", 
  "submenu_43" = "Visites à domicile personnalisées"
)

sliderMenu_24_en <- c(
  "submenu_21" = "Visualization of cohort indicators",
  "submenu_41" = "Censuses and mass distribution campaigns",
  "submenu_42" = "Home care and proactive community care",
  "submenu_43" = "Personalized home visits"
)

url_mapping <- c(
  "submenu_21" = "https://research.pivot-dashboard.org/#shiny-tab-visualisation",
  "submenu_41" = "https://research.pivot-dashboard.org/#shiny-tab-planning-recensement",
  "submenu_42" = "https://research.pivot-dashboard.org/#shiny-tab-planning-resource",
  "submenu_43" = "https://research.pivot-dashboard.org/#shiny-tab-planning-visite"
)
