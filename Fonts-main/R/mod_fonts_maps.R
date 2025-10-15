#' fonts UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @import shiny
#' @import gt
#' @import leaflet
#' @import leaflet.extras
#' @importFrom DT datatable
#' @import openxlsx
#' @import dplyr
#'
mod_fonts_map_ui <- function(id) {
  ns <- NS(id)
  
  last_update <- format(Sys.Date(), "%d/%m/%Y")
  
  tagList(
    fluidRow(
      column(
        width = 12,
        tags$div(
          class = "text-muted text-right",
          style = "font-size: 0.75em; margin: 0 0 8px 0; text-transform: uppercase; position: absolute; right: 15px; top: -1.5rem;",
          # icon("calendar-alt"),
          tags$span(sprintf("Darrera actualització de dades: %s", last_update))
        )
      ),
      
      # MAPA
      column(
        width = 9,
        bs4Dash::box(
          id = "card-map01",
          status = "white",
          solidHeader = TRUE,
          width = NULL,
          title = textOutput(ns("map_title")),
          div(
            id = "bcn-map",
            leafletOutput(ns("map_leaflet"), height = "600px")
          ),
          
          fluidRow(
            width = 12,
            style = "padding: 1rem; display: flex; border-top: 1px solid rgba(0,0,0,.125);",
            
            column(
              width = 4,
              id = ns("col_map_point_type"),   # <-- id
              uiOutput(ns("map_point_type"))
            ),
            column(
              width = 4,
              radioButtons(
                inputId = ns("map_date"),
                label = "Dates de mostreig:",
                choiceNames = list("Últim any disponible", "Periode entre dues dates"),
                choiceValues = list("ultim", "periode"),
                selected = "ultim",
                inline = TRUE
              )
            ),
            column(
              width = 4,
              uiOutput(ns("map_date_interval"))
            )
          )
        )
      ),
      
      # TABLA
      column(
        width = 3,
        bs4Dash::box(
          id = "card-mapInfo",
          solidHeader = TRUE, width = NULL, status = "white",
          title = "Informe font d'aigua",
          uiOutput(ns("map_title_font")),
          uiOutput(ns("map_subtitle_font")),
          uiOutput(
            ns("map_img_font"),
            style = "display: flex; justify-content: center; align-items: center; width: 100%; height: 250px; overflow: hidden; background-color: #f4f6f9; border-radius: 16px; margin: 0.75rem auto 0 auto;"
          ),
          gt::gt_output(ns("map_tab")),
          uiOutput(ns("toggle_button")),
          
          uiOutput(ns("map_tab_footnote"), inline = TRUE),
          uiOutput(
            ns("map_pdf_ui"),
            style = "text-align: center;"
          )
        )
      )
    ),
  )
}

#' fonts Server Functions
#'
#' @noRd
mod_fonts_map_server <- function(id){
  moduleServer(id, function(input, output, session){
    
    ns <- session$ns
    
    # Datasets principales ----
    if (id == "naturals") {
      
      map_dades <- Fonts::app_data |>
        dplyr::filter(fonts_type == "nat") |>
        dplyr::select(installation_descr, installation_id, installation_name,
                      location_x, location_y, inspection_date, punt_mostreig, quality_text) |>
        dplyr::distinct_all() |>
        dplyr::filter(!is.na(location_x) & !is.na(location_y)) |>
        dplyr::mutate(marker_colour = case_when(
          quality_text == "Aigua apta pel consum" ~ "blue",
          quality_text == "Aigua no apta pel consum" ~ "red",
          quality_text == "Amb incidència" ~ "orange",
          quality_text == "Aigua sense garantia sanitària" ~ "yellow",
          TRUE ~ "black"
        ))
      
      id_data <- Fonts::app_data |> dplyr::filter(fonts_type == "nat")
      
    } else {
      
      map_dades <- Fonts::app_data |>
        dplyr::filter(fonts_type == "xarxa") |>
        dplyr::select(full_adress, installation_id, installation_name, area_name,
                      location_x, location_y, inspection_date, mother_date,
                      punt_mostreig, quality_text) |>
        dplyr::distinct_all() |>
        dplyr::filter(!is.na(location_x) & !is.na(location_y)) |>
        dplyr::mutate(marker_colour = case_when(
          quality_text == "Aigua apta pel consum" ~ "blue",
          quality_text == "Aigua no apta pel consum" ~ "red",
          quality_text == "Amb incidència" ~ "orange",
          quality_text == "Aigua sense garantia sanitària" ~ "yellow",
          TRUE ~ "black"
        ))
      
      id_data <- Fonts::app_data |> dplyr::filter(fonts_type == "xarxa")
    }
    
    
    points_sf <- map_dades |>
      sf::st_as_sf(coords = c("location_x", "location_y"), crs = 25831) |>
      sf::st_transform(4326)
    
    points_coords <- sf::st_coordinates(points_sf) |>
      tibble::as_tibble(.name_repair = "minimal") |>
      setNames(c("lon", "lat"))
    
    points_data <- points_coords |>
      dplyr::bind_cols(sf::st_drop_geometry(points_sf))
    
    # Mapa ----
    
    ## Dataset del mapa ----
    map_data <- reactive({
      
      map_points <- points_data
      
      ### Naturals
      if (id == "naturals") {
        
        # Filtro de intervalo de tiempo
        
        ## Último año
        if (input$map_date == "ultim") {
          
          xdata_mapa <- map_points |>
            dplyr::filter(lubridate::year(inspection_date) == lubridate::year(Sys.Date()) - 1)
          
          # Caso no existan observaciones en el último año
          if(nrow(xdata_mapa) == 0) {
            
            max_year <- max(lubridate::year(map_points$inspection_date))
            
            xdata_mapa <- map_points |>
              dplyr::filter(lubridate::year(inspection_date) == max_year)
            
          }
          
          xdata_mapa <- xdata_mapa |>
            dplyr::filter(inspection_date == max(inspection_date), .by = installation_id)
          
        }
        
        ## Intervalo de tiempo
        if (input$map_date == "periode") {
          if (!is.null(input$map_date_interval_val)) {
            
            xdata_mapa <- map_points |>
              dplyr::filter(inspection_date >= input$map_date_interval_val[1],
                            inspection_date <= input$map_date_interval_val[2]) |>
              dplyr::filter(inspection_date == max(inspection_date), .by = installation_id)
            
          } else {
            
            xdata_mapa <- map_points |>
              dplyr::filter(inspection_date == max(inspection_date), .by = installation_id)
            
          }
        }
        
        
      }
      
      ### Públicas
      if (id == "publiques") {
        
        # Filtro de tipo de punto de muestreo
        if (!is.null(input$punto_agua)) {
          
          map_points <- map_points |>
            dplyr::filter(punt_mostreig %in% input$punto_agua)
        }
        
        ## Último año
        if (input$map_date == "ultim") {
          xdata_mapa <- map_points |>
            dplyr::filter(lubridate::year(mother_date) == lubridate::year(Sys.Date()) - 1)
          
          # Caso no existan observaciones en el último año
          if(nrow(xdata_mapa) == 0) {
            
            max_year <- max(lubridate::year(map_points$mother_date))
            
            xdata_mapa <- map_points |>
              dplyr::filter(lubridate::year(mother_date) == max_year)
          }
          
          xdata_mapa <- xdata_mapa |>
            dplyr::filter(mother_date == max(mother_date), .by = installation_id)
        }
        
        ## Intervalo de tiempo
        if (input$map_date == "periode") {
          if (!is.null(input$map_date_interval_val)) {
            
            xdata_mapa <- map_points |>
              dplyr::filter(mother_date >= input$map_date_interval_val[1],
                            mother_date <= input$map_date_interval_val[2]) |>
              dplyr::filter(mother_date == max(mother_date), .by = installation_id)
            
          } else {
            
            xdata_mapa <- map_points |>
              dplyr::filter(mother_date == max(mother_date), .by = installation_id)
            
          }
        }
        
      }
      
      return(xdata_mapa)
      
    })
    
    ## Punto de muestreo  ----
    output$map_point_type <- renderUI({
      
      if(id == "publiques") {
        pickerInput(
          inputId = ns("punto_agua"),
          label = "Tipus de punt d'aigua:",
          choices = list("Fonts públiques", "Armaris de mostreig", "Boques de reg", "Dipòsits", "ETAP"),
          selected = list("Fonts públiques", "Armaris de mostreig", "Boques de reg", "Dipòsits", "ETAP"),
          multiple = TRUE,
          width = "100%"
        )
      }
      
    })
    
    ## Intervalo de tiempo ----
    output$map_date_interval <- renderUI({
      
      req(input$map_date == "periode")
      
      min_start <- id_data |> dplyr::pull(inspection_date) |> min()
      max_start <- id_data |> dplyr::pull(inspection_date) |> max()
      
      n_obs <- map_data() |> nrow()
      
      if (n_obs == 0) {
        
        val_start <- min_start
        val_end <- max_start
        
      } else {
        
        val_start <- map_data() |> dplyr::pull(inspection_date) |> min()
        val_end <- map_data() |> dplyr::pull(inspection_date) |> max()
        
      }
      
      dateRangeInput(
        ns("map_date_interval_val"), "Període:",
        start = val_start,
        end = val_end,
        min = min_start,
        max = max_start,
        separator = " a ", format = "d/m/yyyy", language = "ca", weekstart = 1,
      )
      
    })
    
    ## Título del mapa ----
    output$map_title <- renderText({
      
      if (id == "naturals") {
        "Aigua de Consum / Fonts Naturals"
      } else {
        "Aigua de Consum / Aigua de la Xarxa"
      }
      
    })
    
    ## Leaflet output con íconos SVG por fila ----
    output$map_leaflet <- renderLeaflet({
      
      map_points <- map_data()
      
      # Tooltip con foto circular y etiqueta
      labels <- with(map_points, paste0(
        "<div style='text-align:center;'>",
        "<img src='www/Images/FotoETAP.png' ",
        "style='width:60px; height:60px; border-radius:50%; ",
        "border:2px solid white; box-shadow:0 0 4px rgba(0,0,0,0.3); ",
        "display:block; margin:auto; object-fit:cover;'>",
        "<div style='padding:2px 5px; border-radius:3px; margin:4px auto; width:fit-content; color:#ffffff; background-color:",
        marker_colour, ";'>",
        installation_name,
        "</div>",
        "<div>",
        quality_text, "<br/>",
        format(inspection_date, '%d/%m/%Y'),
        "</div>"
      ))
      
      # Zoom inicial dinámico según dispositivo
      initial_zoom <- if (isTruthy(input$isMobile) && input$isMobile) 6 else 12
      
      # Inicializar mapa base y desactivar zoom por defecto
      m <- leaflet(options = leafletOptions(zoomControl = FALSE)) %>%
        addProviderTiles("CartoDB.Positron", group = "Bàsic") %>%
        addProviderTiles("OpenStreetMap.Mapnik", group = "Carrerer") %>%
        addProviderTiles("Esri.WorldImagery", group = "Satèl·lit") %>%
        setView(lng = 2.17, lat = 41.39, zoom = initial_zoom) %>%
        addMapPane("polygonsPane", zIndex = 410) %>%
        addMapPane("markersPane", zIndex = 420)
      
      # --- Distritos ---
      m <- m %>%
        addPolygons(
          data = Fonts::bcn_distr,
          smoothFactor = 0.5,
          color = "#03c7e8",
          dashArray = "4 3",
          weight = 1.25,
          fillOpacity = 0,
          opacity = .5,
          label = ~NOM,
          labelOptions = labelOptions(direction = 'auto', textsize = '14px'),
          highlightOptions = highlightOptions(weight = 1.25, color = "#03c7e8", opacity = 1, dashArray = ""),
          group = "Districtes",
          layerId = ~paste("Districte", NOM),
          options = pathOptions(pane = "polygonsPane")
        )
      
      # --- Barrios ---
      m <- m %>%
        addPolygons(
          data = Fonts::bcn_barri,
          smoothFactor = 1,
          color = "#03c7e8",
          dashArray = "4 3",
          weight = 1.25,
          fillOpacity = 0,
          opacity = .5,
          label = ~NOM,
          labelOptions = labelOptions(direction = 'auto', textsize = '14px'),
          highlightOptions = highlightOptions(weight = 1.25, color = "#03c7e8", opacity = 1, dashArray = ""),
          group = "Barris",
          layerId = ~paste("Barri", NOM),
          options = pathOptions(pane = "polygonsPane")
        )
      
      # --- CircleMarkers ---
      m <- m %>%
        addCircleMarkers(
          data = map_points,
          lng = ~lon,
          lat = ~lat,
          radius = 12,
          color = "white",
          weight = 1.5,
          fillColor = ~marker_colour,
          fillOpacity = 0.9,
          opacity = 1,
          popup = lapply(labels, HTML),
          layerId = ~installation_id,
          group = "Fonts",
          options = pathOptions(pane = "markersPane"),
          clusterOptions = markerClusterOptions(
            removeOutsideVisibleBounds = FALSE,
            showCoverageOnHover = FALSE,
            spiderfyOnMaxZoom = TRUE,
            maxClusterRadius = 50
          )
        ) %>%
        
        # --- Control de capas ---
        addLayersControl(
          baseGroups = c("Bàsic", "Carrerer", "Satèl·lit"),
          overlayGroups = c("Districtes", "Barris", "Fonts"),
          options = layersControlOptions(collapsed = FALSE)
        ) %>%
        
        # --- Buscador ---
        addSearchFeatures(
          targetGroups = c("Districtes", "Barris", "Fonts"),
          options = searchFeaturesOptions(
            collapsed = FALSE, hideMarkerOnCollapse = TRUE, zoom = 13.5,
            textErr = "La ubicació no s'ha trobat", textCancel = "Cancel·lar",
            textPlaceholder = "Cerca districte, barri o font..."
          )
        ) %>%
        
        hideGroup("Barris") %>%
        
        # --- Interacción personalizada con los marcadores y easyButton ---
        htmlwidgets::onRender(sprintf("
  function(el, x) {
    var map = this;
    map.doubleClickZoom.disable();
    L.control.zoom({position: 'topleft'}).addTo(map);

    // --- Botón de reset de vista inicial sin librerías externas ---
    var ResetControl = L.Control.extend({
      options: { position: 'topleft' },
      onAdd: function (map) {
        var container = L.DomUtil.create('div', 'leaflet-bar leaflet-control leaflet-control-custom');
        container.style.backgroundColor = 'white';
        container.style.width = '34px';
        container.style.height = '34px';
        container.style.cursor = 'pointer';
        container.style.textAlign = 'center';
        container.style.lineHeight = '34px';
        container.innerHTML = '&#128269;'; // icono lupa
        container.title = 'Reset vista inicial';
        container.onclick = function(){
          map.setView([41.39, 2.17], %d);
        }
        return container;
      }
    });
    map.addControl(new ResetControl());

    // --- Resaltar markers ---
    var lastMarker = null;
    function highlightMarker(marker) {
      if (lastMarker) {
        lastMarker.setStyle({
          weight: 1.5,
          color: lastMarker.options._origColor || 'white'
        });
      }
      if (!marker.options._origColor) {
        marker.options._origColor = marker.options.color;
      }
      marker.setStyle({weight: 4, color: 'yellow'});
      lastMarker = marker;
    }

    map.eachLayer(function(layer) {
      if (layer.options && layer.options.group === 'Fonts') {
        layer.on('click', function(e) {
          highlightMarker(layer);
          layer.openPopup();
        });
      }
    });

    map.on('layeradd', function(e) {
      if (e.layer.options && e.layer.options.group === 'Fonts') {
        e.layer.on('click', function() {
          highlightMarker(e.layer);
          e.layer.openPopup();
        });
      }
    });
  }
", initial_zoom))
      
      m
    })
    
    
    ## Click en un marcador - acciones siguientes ----
    map_click <- reactiveVal(NULL)
    
    observeEvent(input$map_leaflet_marker_click, {
      map_click(input$map_leaflet_marker_click$id)
    })
    
    ### Pre click
    observe({
      req(is.null(map_click()))
      
      output$map_title_font <- renderUI(
        HTML(
          glue::glue(
            "<p style='font-size:0.85rem; font-weight:600; background:none;'>Cap font {ifelse(id == 'naturals','natural','pública')} seleccionada, fes clic sobre una de les fonts al mapa per generar un informe amb més informació.</p>"
          )
        )
      )
    })
    
    observe({
      req(is.null(map_click()))
      
      output$map_img_font <- renderUI(NULL)
    })
    
    ### Post click
    shiny::observeEvent(map_click(), {
      
      req(map_click())
      
      map_click_val <- map_click()
      
      points <- map_data() |>
        dplyr::filter(installation_id == map_click_val) |>
        dplyr::distinct_all()
      
      if ("mother_date" %in% names(points)) {
        points <- points |>
          dplyr::filter(inspection_date == mother_date)
      }
      
      ### Titulo actualizado ----
      output$map_title_font <- renderUI({
          
          # Color condicional para título (sobre fondo)
          title_text_color <- ifelse(
            points[["quality_text"]] == "Aigua sense garantia sanitària",
            "grey",
            "white"
          )
          
          # Color condicional para subtítulo
          subtitle_color <- ifelse(
            points[["quality_text"]] == "Aigua sense garantia sanitària",
            "grey",
            points[["marker_colour"]]
          )
          
          HTML(
            paste0(
              "<div style='text-align:center; margin-bottom: .5rem;'>",
              "<small><h6 style='display: inline-flex; color:", title_text_color,
              "; padding: .25rem .5rem; border-radius: .25rem; background-color:", 
              points[["marker_colour"]], ";'>", 
              points[["installation_name"]],
              "</h6></small>",
              "</br>",
              "<strong><span style='font-size: 1rem; color:", subtitle_color, ";'>",
              points[["quality_text"]],
              "</span></strong>",
              "</div>"
            )
          )

      })
      
      ## Subtitulo actualizado ----
      output$map_subtitle_font <- renderUI({
        
        if (id=="naturals") {
          
          descr <- points |>
            dplyr::distinct(installation_descr) |>
            dplyr::pull(installation_descr)
          
          HTML(paste0("<center>",
                      ifelse(is.na(descr), "", descr),
                      "</center>"))
          
        } else {
          
          info_font <- points |>
            dplyr::distinct(punt_mostreig, full_adress, area_name) |>
            dplyr::slice(1)
          
          punt <- info_font$punt_mostreig |> as.character()
          
          inicio_frase <- case_when(punt == "Fonts públiques" ~ "Font situada",
                                    punt == "Armaris de mostreig" ~ "Armari de mostreig situado",
                                    punt == "Boques de reg" ~ "Boca de reg situada",
                                    punt == "Dipòsits" ~ "Dipòsit situado",
                                    punt == "ETAP" ~ "ETAP situada")
          
          HTML(
            glue::glue(
              "<div style='text-align:center'>{inicio_frase} a {info_font$full_adress}{if (!is.na(info_font$area_name)) glue::glue('<div>Zona d\\'abastament {info_font$area_name}</div>') else ''}</div>"
            )
          )
          
        }
      })
      
      ## Foto de la font ----
      output$map_img_font <- renderUI({
        req(map_click())
        
        ruta_fonts <- list.files(
          path = system.file("app/www/Images", package = "Fonts"),
          pattern = as.character(map_click_val)
        )
        
        noms_fonts <- ruta_fonts[stringr::str_detect(ruta_fonts, as.character(map_click_val))]
        
        if (length(noms_fonts) > 0) {
          tags$div(
            #style = "width: 100%; height: 250px; display: flex; justify-content: center; align-items: center; overflow: hidden; background-color: #f0f0f0;",
            tags$img(
              src = paste0("www/Images/", noms_fonts),
              style = "height: auto; width: 100%; object-fit: contain;"
            )
          )
        }
      })
      
      ## Datos - tabla resumen ----
      map_tab_data <- reactive({
        
        req(map_click_val)
        
        insp <- id_data |>
          dplyr::filter(installation_id == map_click_val) |>
          dplyr::select(punt_mostreig, installation_id, installation_name, inspection_date, unique_parameter_code, nom, val_noapt_lim_inf, val_noapt_lim_sup, result_value, unitats, result_text_unit, no_aptitud_cat, incidence_cat, destac_aigua_xarxa, destac_fonts_naturals, mother_date)
        
        if (id == "naturals") {
          
          insp <- insp |>
            dplyr::filter(inspection_date == points$inspection_date, .by = unique_parameter_code)
          
        } else {
          
          insp <- insp |>
            dplyr::filter(mother_date == points$mother_date, .by = unique_parameter_code)
        }
        
        
        if (any(c("Cabal aigua", "Temperatura aigua in situ") %in% insp$nom)) {
          insp <- insp |>
            dplyr::mutate(nom = forcats::fct_inorder(nom),
                          nom = forcats::fct_relevel(nom, "Cabal aigua", "Temperatura aigua in situ")) |>
            dplyr::arrange(nom)
        }
        
        return(insp)
      })
      
      ## Tabla resumen con control del número de filas visibles ----
      show_all <- reactiveVal(FALSE)
      
      observeEvent(input$toggle_rows, {
        show_all(!show_all())
      })
      
      output$map_tab <- gt::render_gt({
        insp_tab <- map_tab_data()
        
        # construir columna de estado antes de seleccionar/filtrar columnas
        insp_tab <- insp_tab |>
          dplyr::mutate(
            ._status = dplyr::case_when(
              no_aptitud_cat == "No apta" ~ "no_apt",
              incidence_cat == "Amb incidència" ~ "incid",
              TRUE ~ NA_character_
            )
          )
        
        # ahora extraer listas (por compatibilidad si las necesitas)
        no_apt_cel <- insp_tab |> dplyr::filter(._status == "no_apt") |> dplyr::pull(nom)
        incidence_cel <- insp_tab |> dplyr::filter(._status == "incid") |> dplyr::pull(nom)
        
        if (id == "naturals") {
          insp_tab <- insp_tab |>
            dplyr::filter(destac_fonts_naturals == 1 | ._status == "no_apt" | ._status == "incid") |>
            dplyr::arrange(nom) |>
            dplyr::select(nom, result_text_unit, ._status)
        } else {
          insp_tab <- insp_tab |>
            dplyr::filter(destac_aigua_xarxa == 1 | ._status == "no_apt" | ._status == "incid") |>
            dplyr::mutate(
              inspection_date = dplyr::case_when(
                inspection_date == mother_date ~ "-",
                .default = inspection_date |> format("%d/%m/%Y") |> as.character()
              )
            ) |>
            dplyr::arrange(nom) |>
            dplyr::select(nom, result_text_unit, inspection_date, ._status)
          
          if (all(insp_tab$inspection_date == "-")) {
            insp_tab <- insp_tab |> dplyr::select(-"inspection_date")
          }
        }
        
        # Limitar filas según el estado del botón y tipo de tabla
        if (!show_all()) {
          n_filas <- if (id == "naturals") 5 else 10
          insp_tab <- insp_tab |> dplyr::slice_head(n = n_filas)
        }
        
        vars_names <- c("Paràmetre" = "nom",
                        "Resultat" = "result_text_unit",
                        "Data de remostreig" = "inspection_date")
        
        # preparar gt a partir del dataframe que incluye ._status
        gt_tbl <- insp_tab |>
          dplyr::mutate(result_text_unit = stringr::str_replace(result_text_unit, "\\.", ",")) |>
          dplyr::rename(dplyr::any_of(vars_names)) |>
          gt::gt()
        
        # estilos: usar la columna ._status para filas exactas
        gt_tbl <- gt_tbl |>
          # tooltip no_apt
          gt::text_transform(
            locations = gt::cells_body(
              columns = "Resultat",
              rows = .data$._status == "no_apt"
            ),
            fn = function(x) {
              lapply(x, function(val) {
                htmltools::HTML(
                  paste0("<span title='🚨 Superació del valor paramètric de no aptitud segons la normativa aplicable' ",
                         "style='text-decoration: none; color: white; cursor: default;'>", val, "</span>")
                )
              })
            }
          ) |>
          # tooltip incidència
          gt::text_transform(
            locations = gt::cells_body(
              columns = "Resultat",
              rows = .data$._status == "incid"
            ),
            fn = function(x) {
              lapply(x, function(val) {
                htmltools::HTML(
                  paste0("<span title='⚠️ Superació del valor paramètric segons la normativa aplicable' ",
                         "style='text-decoration: none; color: white; cursor: default;'>", val, "</span>")
                )
              })
            }
          ) |>
          # fondo + texto blanco para no_apt
          gt::tab_style(
            style = list(
              gt::cell_fill(color = "red"),
              gt::cell_text(color = "white")
            ),
            locations = gt::cells_body(
              columns = "Resultat",
              rows = .data$._status == "no_apt"
            )
          ) |>
          # fondo + texto blanco para incid
          gt::tab_style(
            style = list(
              gt::cell_fill(color = "orange"),
              gt::cell_text(color = "white")
            ),
            locations = gt::cells_body(
              columns = "Resultat",
              rows = .data$._status == "incid"
            )
          ) |>
          # estilo del header
          gt::tab_style(
            style = list(gt::cell_text(weight = "bold")),
            locations = list(gt::cells_column_labels())
          ) |>
          # alineaciones
          gt::cols_align(align = "left", columns = 1:2) |>
          gt::cols_align(align = "center", columns = -c(1, 2)) |>
          # ocultar la columna de estado si existe
          gt::cols_hide(columns = tidyselect::any_of("._status"))
        
        gt_tbl
      })
      
      # ---- Botón "Ver más / Ver menos" ----
      output$toggle_button <- renderUI({
        shiny::actionLink(
          ns("toggle_rows"),
          label = if (show_all()) "Veure menys" else "Veure més",
          style = paste(
            "text-align: center;",
            "margin-top: 8px;",
            "font-weight: 500;",
            "font-size: .9rem;",
            "display: block;",
            "letter-spacing: .01rem;"
          )
        )
      })
      
      
      ## Descarga informe completo PDF ----
      
      output$map_pdf_ui <- renderUI({
        req(map_click())
        downloadLink(ns("map_pdf"), "Informe complet")
      })
      
      output$map_pdf <- downloadHandler(
        filename = function() {
          paste0("aigua_consum_", Sys.Date(), ".pdf")
        },
        content = function(file) {
          
          
          req(map_tab_data())
          req(points)
          
          tab_title <- paste0(
            "<div style='text-align:center;'><h2>",
            points[["installation_name"]],
            "</h2><strong><span style='font-size: 1em;color:",
            points[["marker_colour"]],
            ";'>",
            points[["quality_text"]],
            "</span></strong>",
            "</div>"
          )
          
          pdf_tab <- map_tab_data() |>
            dplyr::filter(!is.na(nom))
          
          ult_mostre_min <- pdf_tab |>
            dplyr::pull(inspection_date) |>
            # Da igual si tiene remuestreos o no porque sigue siendo la fecha minima
            min() |>
            format("%d/%m/%Y")
          
          ult_mostre <- stringr::str_glue(
            "<center><font size = '3%'>Data de l'últim mostreig realitzat: {ult_mostre_min}</font></center><br>"
          )
          
          no_apt_cel <- pdf_tab |>
            dplyr::filter(no_aptitud_cat == "No apta") |>
            dplyr::pull(nom)
          
          incidence_cel <- pdf_tab |>
            dplyr::filter(incidence_cat == "Amb incidència") |>
            dplyr::pull(nom)
          
          if (id == "naturals") {
            
            pdf_tab <- pdf_tab |>
              dplyr::select(nom, result_text_unit)
            
          } else {
            
            pdf_tab <- pdf_tab |>
              dplyr::mutate(
                inspection_date = dplyr::case_when(
                  inspection_date == mother_date ~ "-",
                  .default = inspection_date |> as.character()
                )
              ) |>
              dplyr::select(nom, result_text_unit, inspection_date)
            
            if (all(pdf_tab$inspection_date == "-")) {
              pdf_tab <- pdf_tab |>
                dplyr::select(-"inspection_date")
            }
          }
          
          vars_names <- c("Paràmetre" = "nom",
                          "Resultat" = "result_text_unit",
                          "Data de remostreig" = "inspection_date")
          
          gt_tab <- pdf_tab |>
            # Replace '.' by ',' - discussed
            dplyr::mutate(
              result_text_unit = stringr::str_replace(
                result_text_unit,
                pattern = "\\.",
                replacement = ","
              )) |>
            dplyr::rename(
              dplyr::any_of(vars_names)
            ) |>
            dplyr::arrange(`Paràmetre`)
          
          tempReport <- file.path(tempdir(), "report.Rmd")
          
          file.copy("report.Rmd", tempReport, overwrite = TRUE)
          
          params <- list(gt_tab = gt_tab,
                         points = points,
                         sub = ult_mostre_min,
                         incid = incidence_cel,
                         no_apt = no_apt_cel)
          
          tempReport <- file.path(tempdir(), "report.Rmd")
          
          file.copy("report.Rmd", tempReport, overwrite = TRUE)
          
          params <- list(gt_tab = gt_tab,
                         points = points,
                         sub = ult_mostre_min,
                         incid = incidence_cel,
                         no_apt = no_apt_cel)
          
          rmarkdown::render(
            tempReport,
            output_file = file,
            params = params,
            envir = new.env(parent = globalenv())
          )
        }
      )
      
      ## Pie de la tabla - Fecha de último muestreo ----
      
      output$map_tab_footnote <- renderUI({
        
        req(map_tab_data())
        
        ult_mostre <- map_tab_data() |>
          dplyr::pull(inspection_date) |>
          min() |>
          format("%d/%m/%Y")
        
        HTML(
          stringr::str_glue(
            "<center><font size = '2.5%'>Data de l'últim mostreig realitzat: {ult_mostre}</font></center>"
          )
        )
        
      })
      
    })
    
    
  })
}
