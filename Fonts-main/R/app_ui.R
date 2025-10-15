#' The application User-Interface
#'
#' @param request Internal parameter for `{shiny}`.
#'     DO NOT REMOVE.
#' @import shiny
#' @import shinyWidgets
#' @noRd

source("R/mod_header.R")

app_ui <- function(request) {
  shiny::tagList(
    # Add external resources
    golem_add_external_resources(),
    
    tags$script("
      Shiny.onInputChange('isMobile', window.innerWidth < 768);
      window.addEventListener('resize', function() {
        Shiny.onInputChange('isMobile', window.innerWidth < 768);
      });
    "),
    
    # External Stylesheet
    #shiny::includeCSS(app_sys("app/www/CSS/styles_final.css")),
    ## CSS
    tags$style("
    :root {
      --font-family-sans-serif: 'Roboto', sans-serif !important;
      --font-family-monospace: 'Roboto Slab', serif !important;
    }
    
    body {
      font-family: 'Roboto', sans-serif !important;
    }
    
    .layout-fixed .main-sidebar {
      top: 5rem;
      height: calc(100vh - 5rem);
      bottom: 0;
    }
    
    .content-wrapper {
      height: calc(100vh - 5rem) !important;
      min-height: calc(100vh - 5rem) !important;
    }
    
    .navbar-right {
      display: none;
    }
    
    #sidebar-logo-container {
      position: absolute;
      bottom: 0;
      width: 100%;
      text-align: center;
    }
    
    #sidebar {
      background-color: #f4f6f9;
      border-right: 1px solid rgb(194, 194, 194) !important;
    }
    
    .content-wrapper {
      background-color: #ffffff;
    }
    
    .card {
      border-radius: 1.5rem;
      box-shadow: 0px 0px 2px 0px rgba(29, 31, 33, 0.14), 0px 2px 4px 0px rgba(29, 31, 33, 0.16) !important;
      border-color: rgba(40,70,94,0.1) !important;
    }
      
    #card-map01, #card-mapInfo {
      min-height: calc(100vh - 90px - 6rem);
      overflow: hidden;
    }
    
    .card-header {
      background-color: rgb(255 255 255 / 0%) !important;
      height: 3.625rem;
      display: flex;
      align-items: center;
    }
    
    /* Logo Pie */
    .user-panel img {
      width: 3rem;
    }
    .elevation-2 {
      box-shadow: none !important;
    }
    .img-circle {
      border-radius: 0;
    }
    .user-panel .image {
      padding-left: .25rem;
    }
    .user-panel {
      align-items: center;
    }
    .info {
      background: transparent;
      box-shadow: none;
    }
    /* Fin Logo Pie */
    
    /* Input */
    .leaflet-control-search.search-exp {
      border: 1px solid rgba(0,0,0,.2);
      display: flex;
      align-items: center;
    }

    .leaflet-container .leaflet-control-search {
      border-radius: 8px;
    }

    .leaflet-control-search .search-button {
      background: url(b110a6248f50f33e02d1.png) no-repeat 4px 4px #fff; /* VER cambiar .png */
      border-radius: 8px;
    }

    .leaflet-control-search .search-input {
      border: none;
      margin: 6px 0 6px 6px
    }
    /* */

    .leaflet-touch .leaflet-control-layers {
      border: 1px solid rgba(0,0,0,.2);
    }

    .leaflet-control-layers {
      border-radius: 8px;
    }

    .leaflet-control-layers-expanded {
      padding: 10px 16px 3px 12px;
    }
    /**/

    .leaflet-bar {
      border-radius: 8px;
    }

    .leaflet-touch .leaflet-bar a:first-child {
      border-top-left-radius: 8px;
      border-top-right-radius: 8px;
    }

    .leaflet-touch .leaflet-bar a:last-child {
      border-bottom-left-radius: 8px;
      border-bottom-right-radius: 8px;
    }
    
    .leaflet-touch .leaflet-bar {
      border: 1px solid rgba(0,0,0,.2);
      width: fit-content;
    }
    
    /**/

    .leaflet-bar button:last-of-type {
      border-bottom-left-radius: 8px;
      border-bottom-right-radius: 8px;
    }

    .leaflet-bar button:first-of-type {
      border-top-left-radius: 8px;
      border-top-right-radius: 8px;
    }

    .btn {
      padding: .5rem 1rem;
      border-radius: 14px;
    }

    .btn-light {
      background-color: #ffffff;
      border-color: rgba(0,0,0,.2);
    }
    /**/

    .shiny-options-group {
      margin-top: .5rem !important; /* VER */
    }
    
    .radio-inline {
      margin: 0 8px;
    }
    
    .col-sm-4, .col-sm-6 {
      padding-right: 15px;
      padding-left: 15px;
    }
    
    label:not(.form-check-label):not(.custom-file-label) {
      font-weight: 400;
    }
    
    .dataTables_wrapper .dataTables_paginate .paginate_button {
      border-radius: 8px;
    }
    
    .dataTables_wrapper .dataTables_length select {
      border-radius: 8px;
    }
    /* FIN Input */
    
    .btn-warning {
      background-image: url(../www/Logo/aspb-arrow-bottom-icon.svg) !important;
      background-repeat: no-repeat;
      background-size: 1.5625rem !important;
      background-position-x: left;
      background-position-y: center;
      background-origin: content-box;
      padding: 0.5rem 1.5rem 0.5rem 0.5rem !important;
      border: solid 2px #333 !important;
      border-radius: 25px;
      font-weight: 500 !important;
      color: #000;
      height: fit-content;
      width: fit-content;
      float: right;
      z-index: 1040;
      position: relative;
    }
    
    .btn-warning:hover, .btn-warning:active, .btn-warning:focus, .btn-warning:not(:disabled):not(.disabled):active {
      background-image: url(../www/Logo/aspb-arrow-bottom-icon_white.svg) !important;
      background-color: #000;
      color: #fff;
    }
    
    .flex-end {
      display: flex !important;
      justify-content: flex-end !important;
    }
    
    .fa-download {
      width: 1.75rem;
      color: rgb(245 245 245 / 0%);
      transform: translateX(-5px);
    }
    
    .dataTables_wrapper {
      top: -2.5rem;
    }
    
    .card-body {
      padding: 1.625rem;
    }
    
    .row {
      margin-right: 0;
      margin-left: 0;
    }
    
    td {
      /* max-width: 150px; */
      white-space: nowrap;
      overflow: hidden;
      text-overflow: ellipsis;
    }
    
    .gt_table {
      width: 100% !important;
      margin-top: 1.5rem;
      /*margin-bottom: .75rem;*/
    }
    
    .gt_row,
    .gt_col_heading {
      padding: 8px 16px !important;
    }
    
    .leaflet-marker-icon.leaflet-interactive {
      border-radius: 50%;
    }
    
    /* Contenedor del popup tipo tooltip */
    .tooltip-fonts-popup {
      text-align: center;
      font-size: 14px;
      line-height: 1.2;
      background: rgba(255, 255, 255, 0.95); /* fondo semitransparente */
      border-radius: 12px;
      padding: 8px 12px;
      box-shadow: 0 4px 10px rgba(0,0,0,0.25);
    }

    /* Imagen circular */
    .tooltip-fonts-popup .tooltip-img {
      width: 60px;
      height: 60px;
      border-radius: 50%;
      border: 2px solid white;
      box-shadow: 0 0 4px rgba(0,0,0,0.3);
      display: block;
      margin: 0 auto 6px auto;
      object-fit: cover;
    }
    
    .dataTables_wrapper .dataTables_length {
      float: left !important;
    }
    
    .input-daterange .input-group-addon {
      padding: 0 5px;
    }
    
    .card-header .card-tools {
      display: none !important;
    }

    #psaorqaovz .gt_table {
      font-size: .95rem;
    }
    
    #naturals-map_subtitle_font {
      position: absolute;
      width: calc(100% - 1.625rem * 2);
      color: #ffffff;
      font-size: .9rem;
      transform: translateY(calc(250px - 100%));
      padding: 0 1rem;
      z-index: 1000;

      display: -webkit-box;
      -webkit-line-clamp: 2;
      -webkit-box-orient: vertical;
      overflow: hidden;
      text-overflow: ellipsis;
      transition: all 0.3s ease;
      cursor: pointer;
    }
    
    #publiques-map_subtitle_font {
      color: #000000;
      font-size: .9rem;
      padding: 1rem 0;
    }
    
    #publiques-map_subtitle_font:hover,
    #naturals-map_subtitle_font:hover {
      -webkit-line-clamp: unset;
      overflow: visible;
      /*width: max-content;*/
      max-width: 500px;
    }
    
    #publiques-map_title_font,
    #naturals-map_title_font {
      height: 3.625rem;
    }
    
    .leaflet-pane > svg path {
      stroke: white !important;
    }
    
    .leaflet-pane > svg path:hover {
      stroke: yellow !important;
    }
    
    #naturals-col_map_point_type {
      display: none;
    }
    
    #publiques-map_img_font::before,
    #publiques-map_img_font {
      display: none !important;
    }
    
    #naturals-map_img_font:empty::before {
      display: none !important;
      background: none !important;
    }
    
    #naturals-map_img_font:empty {
      background: none !important;
    }

    /* Desktop */
    @media only screen and (min-width: 768px) {
      .navbar-white {
        position: absolute;
        width: 4.6rem;
        background-color: #ffffff;
        transform: translateX(-4.6rem);
        z-index: 10000;
        border-right: 1px solid rgb(194, 194, 194) !important;
      }
      
      .os-content {
        padding-top: 4.6rem !important;
      }
      
      .navbar {
        padding: calc(.5rem + 5px);
      }
      
      .tab-content {
        padding: 30px 15px;
      }
      
      #publiques-row-padding {
        padding-bottom: .5rem !important;
      }
      
      #publiques-map_img_font::before,
      #naturals-map_img_font::before {
        content: '';
        position: absolute;
        inset: calc(1.625rem + 3.625rem *2 + .75rem) 1.625rem 0 1.625rem;
        background: linear-gradient(to top, rgba(0, 0, 0, 0.6), rgba(0, 0, 0, 0));
        mix-blend-mode: multiply;
        z-index: 0;
        height: 250px;
        width: calc(100% - 1.625rem * 2);
        border-radius: 16px;
      }
    }
    
    /* Mobile */
    @media only screen and (max-width: 768px) {
      .navbar-white {
        position: absolute;
        width: 100%;
        border-bottom: 1px solid rgb(194, 194, 194) !important;
        z-index: 10000;
        background-color: #e9e9e9;
      }
      
      .os-content {
        padding-top: 4rem !important;
      }
      
      .content-wrapper>.content {
        padding: 0 !important;
      }
      
      .tab-content {
        padding: 90px 0 15px 0;
      }
      
      .container-fluid {
        padding-right: 0;
        padding-left: 0;
      }
      
      .card-body {
        padding: 0;
      }

      /* Zoom control */
      .leaflet-control-zoom {
        transform: scale(0.9);
      }
    
      /* Buscador */
      .leaflet-control-search {
        width: 80% !important;
      }
    
      /* Caja del buscador */
      .leaflet-control-search input {
        width: 100% !important;
        font-size: 0.9em;
      }
      
      .leaflet-touch .leaflet-control-layers {
        transform: translate(0, 380px);
      }
      
      #card-mapInfo .card-body,
      #tab-inici .card-body,
      #publiques-row-padding {
        padding: 1rem !important;
      }
      
      .card {
        box-shadow: none;
      }
      
      .card .border-right {
        border-right: 0 !important;
      }
      
      .logos-colaboradores {
        margin: 0;
        display: flex;
        flex-direction: column;
        flex-wrap: nowrap;
        gap: 2rem;
      }
      
      #publiques-map_img_font::before,
      #naturals-map_img_font::before {
        content: '';
        position: absolute;
        inset: calc(1rem + 3.625rem * 2 + .75rem) 1rem 0 1rem;
        background: linear-gradient(to top, rgba(0, 0, 0, 0.6), rgba(0, 0, 0, 0));
        mix-blend-mode: multiply;
        z-index: 0;
        height: 250px;
        width: calc(100% - 1rem * 2);
        border-radius: 16px;
      }
    }
    "),
    ## Fin CSS
    
    # NEW
    mod_header_ui("header"),
    
    # Dashboard Page
    bs4Dash::bs4DashPage(
      skin = "black-light",
      
      bs4Dash::dashboardHeader(
        title = NULL,
        titleWidth = NULL,
        disable = FALSE,
        .list = NULL,
        leftUi = NULL,
        rightUi = NULL,
        skin = "light",
        status = "white",
        border = TRUE,
        compact = FALSE,
        sidebarIcon = shiny::icon("bars"),
        controlbarIcon = shiny::icon("table-cells"),
        fixed = FALSE
      ),
      # Sidebar
      sidebar = bs4Dash::bs4DashSidebar(
        disable = FALSE,
        width = NULL,
        skin = "light",
        status = "gray-dark",
        elevation = 0,
        collapsed = TRUE,
        minified = TRUE,
        expandOnHover = FALSE,
        fixed = TRUE,
        id = "sidebar",
        #customArea = NULL,
        bs4Dash::bs4SidebarMenu(
          
          bs4Dash::bs4SidebarMenuItem(
            "Inici",
            tabName = "inici", icon = icon("house", lib = "font-awesome")
          ),
          
          bs4Dash::bs4SidebarMenuItem(
            "Aigua de la xarxa",
            tabName = "fonts_pub", icon = icon("faucet-drip"),
            bs4Dash::bs4SidebarMenuSubItem(
              "Mapa",
              tabName = "mapa1", icon = icon("map")
            ),
            bs4Dash::bs4SidebarMenuSubItem(
              "Dades",
              tabName = "taula1", icon = icon("table"))
          ),
          
          bs4Dash::bs4SidebarMenuItem(
            "Fonts Naturals",
            tabName = "fonts_nat", icon = icon("droplet"),
            bs4Dash::bs4SidebarMenuSubItem(
              "Mapa",
              tabName = "mapa2", icon = icon("map")
            ),
            bs4Dash::bs4SidebarMenuSubItem(
              "Dades",
              tabName = "taula2", icon = icon("table"))
          ),
          
          bs4Dash::bs4SidebarMenuItem(
            "Sobre aquest web",
            tabName = "sobre", icon = icon("question"),
            bs4Dash::bs4SidebarMenuSubItem(
              "Presentació",
              tabName = "presentacio", icon = icon("info")
            ),
            bs4Dash::bs4SidebarMenuSubItem(
              "Crèdits i autories",
              tabName = "credits-autories", icon = icon("signature")
            ),
            bs4Dash::bs4SidebarMenuSubItem(
              "Metodologia",
              tabName = "metodologia", icon = icon("cog")
            ),
            bs4Dash::bs4SidebarMenuSubItem(
              "Avís legal",
              icon = icon("balance-scale"),
              href = "https://www.aspb.cat/avis-legal/",
              newTab = TRUE))
        ),
        
        div(
          id = "sidebar-logo-container",
          bs4Dash::sidebarUserPanel(
            image = "www/Logo/ASPBisotipo_color.svg",
            name = HTML('<small>© Copyright 2024 ASPB</small>')
            # name = "Aigua de consum /"
          )
        )
        
      ),
      
      # Body
      body = bs4Dash::bs4DashBody(
        
        # Tabs content
        bs4Dash::tabItems(
          # Inici
          bs4Dash::tabItem(
            tabName = "inici",
            div(
              id = "tab-inici",
              htmlTemplate(app_sys("app/www/HTML/inici.html"))
            )
          ),
          
          # Aigua de la xarxa - Mapa
          bs4Dash::tabItem(tabName = "mapa1", mod_fonts_map_ui("publiques")),
          
          # Aigua de la xarxa - Taula
          bs4Dash::tabItem(tabName = "taula1", mod_fonts_tab_ui("publiques")),
          
          # Fonts Naturals - Mapa
          bs4Dash::tabItem(tabName = "mapa2", mod_fonts_map_ui("naturals")),
          
          # Fonts Naturals - Taula
          bs4Dash::tabItem(tabName = "taula2", mod_fonts_tab_ui("naturals")),
          
          # Presentació
          bs4Dash::tabItem(
            tabName = "presentacio", 
            htmlTemplate(app_sys("app/www/HTML/presentacio.html"))
          ),
          
          # Crèdits i Autories
          bs4Dash::tabItem(
            tabName = "credits-autories", 
            htmlTemplate(app_sys("app/www/HTML/credits-autories.html"))
          ),
          
          # Metodologia
          bs4Dash::tabItem(
            tabName = "metodologia", 
            htmlTemplate(app_sys("app/www/HTML/metodologia.html"))
          )
          
        )
      )
    )
  )
}

#' Add external Resources to the Application
#'
#' This function is internally used to add external
#' resources inside the Shiny application.
#'
#' @import shiny
#' @importFrom golem add_resource_path activate_js favicon bundle_resources
#' @noRd
golem_add_external_resources <- function() {
  add_resource_path(
    "www",
    app_sys("app/www")
  )
  
  tags$head(
    favicon(),
    bundle_resources(
      path = app_sys("app/www"),
      app_title = "Fonts"
    )
  )
  
  tags$head(
    tags$link(rel = "stylesheet", href = "https://cdnjs.cloudflare.com/ajax/libs/font-awesome/4.7.0/css/font-awesome.min.css")
  )
  
}
