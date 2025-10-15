library(shiny)
library(bs4Dash)
library(thematic)
library(waiter)
library(leaflet)
library(leaflet.extras)
library(leaflet.extras2)
library(terra)
library(raster)
library(dplyr)
library(shinyWidgets)
library(DT)
library(golem)

thematic_shiny()

source("R/mod_header.R")
source("R/mod_nav.R")
source("R/mod_fonts_maps.R")
source("R/mod_fonts_tabs.R")

## ________________________________________________________________________________________________________________________________________________________ ##
## card Inici
cards_inici <- tabItem(
  tabName = "Inici",
  box(
    id = "inici",
    title = "Inici", 
    closable = TRUE, 
    maximizable = TRUE,
    width = 12,
    status = "warning", 
    solidHeader = FALSE, 
    collapsible = TRUE
  )
)

## ________________________________________________________________________________________________________________________________________________________ ##
## card Mapa Aigua de la Xarxa
cards_mapa_aigua_de_la_xarxa <- tabItem(
  tabName = "mapa1",
  box(
    id = "mapa-aigua_de_la_xarxa",
    title = "Aigua de la Xarxa - Mapa", 
    closable = TRUE, 
    maximizable = TRUE,
    width = 12,
    status = "warning", 
    solidHeader = FALSE, 
    collapsible = TRUE,
    ## Módulo
    mod_fonts_map_ui("publiques")
  )
)

## card Dades Aigua de la Xarxa
cards_dades_aigua_de_la_xarxa <- tabItem(
  tabName = "taula1",
  box(
    id = "dades-aigua_de_la_xarxa",
    title = "Aigua de la Xarxa - Dades",
    closable = TRUE, 
    maximizable = TRUE,
    width = 12,
    status = "warning", 
    solidHeader = FALSE, 
    collapsible = TRUE,
    ## Módulo
    mod_fonts_tab_ui("publiques")
  )
)

## ________________________________________________________________________________________________________________________________________________________ ##
## card Mapa Fonts Naturals
cards_mapa_fonts_naturals <- tabItem(
  tabName = "mapa1",
  box(
    id = "mapa-fonts_naturals",
    title = "Fonts Naturals - Mapa", 
    closable = TRUE, 
    maximizable = TRUE,
    width = 12,
    status = "warning", 
    solidHeader = FALSE, 
    collapsible = TRUE,
    ## Módulo
    mod_fonts_map_ui("naturals")
  )
)

# card Dades Fonts Naturals
cards_dades_fonts_naturals <- tabItem(
  tabName = "taula2",
  box(
    id = "dades-fonts_naturals",
    title = "Fonts Naturals - Dades",
    closable = TRUE, 
    maximizable = TRUE,
    width = 12,
    status = "warning", 
    solidHeader = FALSE, 
    collapsible = TRUE,
    ## Módulo
    mod_fonts_tab_ui("naturals")
  )
)

## ________________________________________________________________________________________________________________________________________________________ ##
## tab_cards_tab ----
cards_sobre_aquest_web <- tabItem(
  tabName = "Sobre_Aquest_Web",
  fluidRow(
    column(
      width = 12,
      tabBox(
        title = "Title",
        side = "right",
        id = "tabcard2",
        type = "tabs",
        elevation = 2,
        width = 12,
        status = "warning",
        maximizable = TRUE,
        collapsible = TRUE, 
        closable = TRUE,
        selected = "Presentació",
        tabPanel(
          "Presentació",
          "Lorem Ipsum is simply dummy text of the printing and
          typesetting industry. Lorem Ipsum has been the industry's
          standard dummy text ever since the 1500s, when an unknown
          printer took a galley of type and scrambled it to make a
          type specimen book. It has survived not only five centuries,
          but also the leap into electronic typesetting, remaining
          essentially unchanged. It was popularised in the 1960s with
          the release of Letraset sheets containing Lorem Ipsum passages,
          and more recently with desktop publishing software like Aldus
          PageMaker including versions of Lorem Ipsum."
        ),
        tabPanel(
          "Crèdits i autories",
          "Lorem Ipsum is simply dummy text of the printing and
          typesetting industry. Lorem Ipsum has been the industry's
          standard dummy text ever since the 1500s, when an unknown
          printer took a galley of type and scrambled it to make a
          type specimen book. It has survived not only five centuries,
          but also the leap into electronic typesetting, remaining
          essentially unchanged. It was popularised in the 1960s with
          the release of Letraset sheets containing Lorem Ipsum passages,
          and more recently with desktop publishing software like Aldus
          PageMaker including versions of Lorem Ipsum."
        ),
        tabPanel(
          "Metodologia",
          "Lorem Ipsum is simply dummy text of the printing and
          typesetting industry. Lorem Ipsum has been the industry's
          standard dummy text ever since the 1500s, when an unknown
          printer took a galley of type and scrambled it to make a
          type specimen book. It has survived not only five centuries,
          but also the leap into electronic typesetting, remaining
          essentially unchanged. It was popularised in the 1960s with
          the release of Letraset sheets containing Lorem Ipsum passages,
          and more recently with desktop publishing software like Aldus
          PageMaker including versions of Lorem Ipsum."
        ),
        tabPanel(
          "Avís legal",
          "Lorem Ipsum is simply dummy text of the printing and
          typesetting industry. Lorem Ipsum has been the industry's
          standard dummy text ever since the 1500s, when an unknown
          printer took a galley of type and scrambled it to make a
          type specimen book. It has survived not only five centuries,
          but also the leap into electronic typesetting, remaining
          essentially unchanged. It was popularised in the 1960s with
          the release of Letraset sheets containing Lorem Ipsum passages,
          and more recently with desktop publishing software like Aldus
          PageMaker including versions of Lorem Ipsum."
        )
      )
    )
  )
)
## ________________________________________________________________________________________________________________________________________________________ ##
if (interactive()) {
  library(shiny)
  library(bs4Dash)
  
  tabs <- tabItems(.list = lapply(1:7, function(i) {
    tabItem(tabName = sprintf("Tab%s", i), sprintf("Tab %s", i))
  }))
  
  app_ui <- function(request) {
    tagList(

        #tags$head(
        #tags$link(rel = "stylesheet", type = "text/css", href = "sccs/style.css")
        #),
        
        ## CSS
        tags$style("
    :root {
      --font-family-sans-serif: 'Roboto', sans-serif !important;
      --font-family-monospace: 'Roboto Slab', serif !important;
    }
    
    body {
      font-family: 'Roboto', sans-serif !important;
    }
    
    .navbar-nav {
      width: 100%;
      justify-content: center;
      white-space: nowrap;
    }
    
    .navbar-nav-h6 {
      margin: auto;
      font-family: var(--font-family-monospace) !important;
      white-space: nowrap;
      padding-right: 1rem;
      padding-left: 1rem;
    }
    
    .fa-bars:before, .fa-navicon:before {
      content: 'Menú' !important;
      font-family: 'Roboto', sans-serif;
      font-size: .9rem;
      font-weight: 400;
      text-transform: uppercase;
      border: 1px solid rgba(0,0,0,.5);
      border-radius: 2rem;
      padding: .5rem .75rem;
    }
    .navbar {
      background-color: #F6F6F6 !important;
      height: 5rem;
    }
    
    .content-wrapper {
      background-color: #ffffff;
    }
    .card {
      border-radius: 1.5rem;
      box-shadow: 0px 0px 2px 0px rgba(29, 31, 33, 0.14), 0px 2px 4px 0px rgba(29, 31, 33, 0.16) !important;
      border-color: rgba(40,70,94,0.1) !important;
    }
    
    
    /* Mobile */
    @media only screen and (max-width: 768px) {
      .sidebar-menu {
        display: none;
      }
      .navbar-expand .navbar-nav {
        width: auto;
      }
      #sidebar .sidebar-menu {
        display: block !important;
      }
      .mb-3 {
        height: 4rem;
        display: flex !important;
        align-items: center;
      }
    }
    
    /* Desktop */
    @media only screen and (min-width: 768px) {
      aside {
        display: none;
      }
      .content-wrapper {
        margin-left: 0px !important;
      }
      .main-header {
        margin-left: 0 !important;
      }

      .navbar-nav .nav-item .nav-link {
        display: none;
      }
      
      .sidebar-menu .nav-item .nav-link {
        display: block !important;
      }
      
      .dropdown-menu {
        top: calc(3.75rem - 1px);
      }
    }
    
    "),
        ## Fin CSS
        
        golem_add_external_resources(),
        mod_header_ui("header"),
        
        # UI principal del dashboard
        dashboardPage(
          header = mod_nav_ui("nav"),
          
          ## ________________________________________________________________________________________________________________________________________________________ ##
          ## Sidebar Mobile
          sidebar = bs4Dash::dashboardSidebar(
            fixed = TRUE,
            skin = "light",
            id = "sidebar",
            
            bs4Dash::sidebarUserPanel(
              image = "https://adminlte.io/themes/v3/dist/img/AdminLTELogo.png",
              name = "Aigua de consum /"
            ),
            
            bs4Dash::sidebarMenu(
              id = "current_tab",
              flat = FALSE,
              compact = FALSE,
              childIndent = TRUE,
              
              bs4Dash::menuItem(
                "Inici",
                tabName = "Inici"
              ),
              
              bs4Dash::menuItem(
                text = "Aigua de la Xarxa",
                startExpanded = FALSE,
                bs4Dash::menuSubItem(
                  text = "Mapa",
                  tabName = "mapa1",
                  icon = icon("circle")
                ),
                bs4Dash::menuSubItem(
                  text = "Dades",
                  tabName = "taula1",
                  icon = icon("angle-right")
                )
              ),
              
              bs4Dash::menuItem(
                text = "Fonts Naturals",
                startExpanded = FALSE,
                bs4Dash::menuSubItem(
                  text = "Mapa",
                  tabName = "mapa1",
                  icon = icon("circle")
                ),
                bs4Dash::menuSubItem(
                  text = "Dades",
                  tabName = "taula2",
                  icon = icon("circle")
                )
              ),
              
              bs4Dash::menuItem(
                "Sobre Aquest Web",
                tabName = "Sobre_Aquest_Web"
              )
            )
          ),
          
          body = dashboardBody(
            tabItems(
              cards_inici,
              cards_mapa_aigua_de_la_xarxa,
              cards_dades_aigua_de_la_xarxa,
              cards_mapa_fonts_naturals,
              cards_dades_fonts_naturals,
              cards_sobre_aquest_web
            )
          ),
          
          footer = dashboardFooter(
            fixed = FALSE,
            left = "Darrera actualització de dades: 02/07/2025",
            right = a(
              href = "https://www.aspb.cat/",
              target = "_blank", "© Copyright 2025 ASPB"
            )
          ),
          
        )
      )
  }
}

golem_add_external_resources <- function() {
  add_resource_path(
    "www",
    app_sys("app/www")
  )
  tags$head(
    bundle_resources(
      path = app_sys("app/www"),
      app_title = "Fonts"
    )
  )
}

