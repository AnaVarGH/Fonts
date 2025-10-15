#' fonts UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @import shiny
#' @import shinyWidgets
#' @import leaflet
#' @import leaflet.extras
#' @importFrom DT datatable
#' @import openxlsx
#' @import dplyr
#' @import readr
#'
mod_fonts_tab_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    fluidRow(
      bs4Dash::box(
        title = textOutput(ns("tab_title1")),
        width = 12, solidHeader = TRUE, status = "white", collapsible = TRUE, collapsed = FALSE,
        
        fluidRow(
          id = ns("row-padding"),
          column(
            width = 4,
            uiOutput(ns("tab_font"))
          ),
          column(
            width = 4,
            uiOutput(ns("tab_districte"))
          ),
          column(
            width = 4,
            uiOutput(ns("tab_point_type"))
          ),
          #column(
            #width = 4,
            #uiOutput(ns("tab_date_interval"))
          #)
        ),
        
        fluidRow(
          id = ns("row-padding"),
          column(
            width = 4,
            radioButtons(
              inputId = ns("tab_date"),
              label = "Dates de mostreig:",
              choiceNames = list("Últim mostreig", "Periode entre dues dates"),
              choiceValues = list("ultim", "periode"),
              selected = "ultim",
              inline = TRUE,
              width = "100%"
            )
          ),
          column(
            width = 4,
            prettySwitch(
              inputId = ns("tab_complete"),
              label = "Anàlisi completa",
              value = FALSE,
              status = "primary",
              fill = TRUE
            )
          ),
          column(
            width = 4,
            uiOutput(ns("tab_param_type"))
          )
        )
        
      )
    ),
    fluidRow(
      bs4Dash::box(
        title = textOutput(ns("tab_title2")),
        width = 12,
        solidHeader = TRUE,
        status = "white",
        column(
          id = ns("row-padding"),
          width = 12,
          #HTML("<hr>"),
    
          # DT::dataTableOutput(ns("tab_output"))
          div(
            style = "overflow-x:auto;",
            actionButton(
              ns("tab_excel"),
              "Descarregar",
              #"Descarrega les dades seleccionades",
              icon = icon("download"),
              class = "btn-warning"
            ),
            DT::dataTableOutput(ns("tab_output"))
          )
        )
      )
    )
  )
}

#' fonts Server Functions
#'
#' @noRd
mod_fonts_tab_server <- function(id){
  moduleServer(id, function(input, output, session){

    ns <- session$ns

    # Dataset principal ----

    if (id == "naturals") {

      raw_data <- Fonts::app_data |>
        dplyr::filter(fonts_type == "nat") |>
        janitor::remove_empty(which = "cols")

    } else {

      raw_data <- Fonts::app_data |>
        dplyr::filter(fonts_type == "xarxa") |>
        janitor::remove_empty(which = "cols")

    }

    # Tabla ----

    ## Título ----

    output$tab_title1 <- renderText({

      if (id == "naturals") {
        "Aigua de Consum / Fonts Naturals - Selecciona les fonts o usa un dels altres filtres"
      } else {
        "Aigua de Consum / Aigua de la Xarxa - Selecciona els punts d'aigua o usa un dels altres filtres"
      }

    })
    
    ## Título de tabla ----
    output$tab_title2 <- renderText({
      
      if (id == "naturals") {
        "Aigua de Consum / Fonts Naturals"
      } else {
        "Aigua de Consum / Aigua de la Xarxa"
      }
      
    })

    ## Selección de fonts ----

    output$tab_font <- renderUI({

      if (id == "naturals") {

        lab1 <- "Fonts naturals:"
        lab2 <- "Selecciona les fonts naturals"

      } else {

        lab1 <- "Aigua de la xarxa:"
        lab2 <- "Selecciona els punts d'aigua de xarxa"

      }

      # Fonts

      pickerInput(
        ns("font_select"),
        lab1,
        choices = raw_data |> dplyr::pull(installation_name) |> as.character() |> unique(),
        selected = raw_data |> dplyr::pull(installation_name) |> as.character() |> unique(),
        options = list(
          `actions-box` = TRUE,
          `selected-text-format` = "count > 3",
          `deselect-all-text` = "Eliminar selecció",
          `select-all-text` = "Seleccionar totes",
          `none-selected-text` = "Selecciona una opció",
          `all-selected-text` = "Totes seleccionades",
          `count-selected-text` = "S'han seleccionat {0} fonts d'un total de {1}",
          title = lab2
        ),
        multiple = TRUE,
        width = "100%"
      )
    })



    ## Distrito ----

    output$tab_districte <- renderUI({

      if (id == "naturals") return(NULL)

      pickerInput(
        ns("district_select"),
        "Districte:",
        choices = raw_data |> dplyr::pull(district_name) |> unique() |> sort(),
        selected = raw_data |> dplyr::pull(district_name) |> unique() |> sort(),
        options = list(
          `actions-box` = TRUE,
          `selected-text-format` = "count > 3",
          `deselect-all-text` = "Eliminar selecció",
          `select-all-text` = "Seleccionar tots",
          `none-selected-text` = "Selecciona una opció",
          `all-selected-text` = "Tots seleccionats",
          `count-selected-text` = "S'han seleccionat {0} districtes d'un total de {1}",
          title = "Selecciona els districtes"
        ),
        multiple = TRUE,
        width = "100%"
      )
    })

    ## Actualizar fonts seleccionadas tabla según punt de mostreig ----

    observe({
      req(id == "publiques" & (length(input$punto_agua) < n_distinct(raw_data$punt_mostreig) | length(input$district_select) < n_distinct(raw_data$district_name)))

      update_fonts <- raw_data |>
        dplyr::filter(punt_mostreig %in% input$punto_agua & district_name %in% input$district_select) |>
        dplyr::pull(installation_name) |>
        as.character() |>
        unique()

      updatePickerInput(session = session,
                        inputId = "font_select",
                        choices = update_fonts,
                        selected = update_fonts,
                        choicesOpt = list(
                          `actions-box` = TRUE,
                          `selected-text-format` = "count > 3",
                          `deselect-all-text` = "Eliminar selecció",
                          `select-all-text` = "Seleccionar totes",
                          `none-selected-text` = "Selecciona una opció",
                          `all-selected-text` = "Totes seleccionades",
                          `count-selected-text` = "S'han seleccionat {0} fonts d'un total de {1}",
                          title = "Selecciona les fonts"
                        )
      )
    })

    ## Intervalo de fechas ----

    output$tab_date_interval <- renderUI({

      req(input$tab_date == "periode")

      min_start <- raw_data |> dplyr::pull(inspection_date) |> min()
      max_start <- raw_data |> dplyr::pull(inspection_date) |> max()

      n_obs <- tab_data() |> nrow()

      if (n_obs == 0) {

        val_start <- min_start
        val_end <- max_start

      } else {

        val_start <- tab_data() |> dplyr::pull(`Data mostreig`) |> min()
        val_end <- tab_data() |> dplyr::pull(`Data mostreig`)|> max()

      }

      dateRangeInput(
        ns("tab_date_interval_val"), "Període:",
        start = val_start,
        end = val_end,
        min = min_start,
        max = max_start,
        separator = " a ", format = "d/m/yyyy", language = "ca", startview = "month"
      )

    })

    ## Punto de muestreo ----

    output$tab_point_type <- renderUI({

      if (id == "naturals") return(NULL)

      pickerInput(
        inputId = ns("punto_agua"),
        label = "Tipus de punt d'aigua:",
        choices = list("Fonts públiques", "Armaris de mostreig", "Boques de reg", "Dipòsits", "ETAP"),
        selected = list("Fonts públiques", "Armaris de mostreig", "Boques de reg", "Dipòsits", "ETAP"),
        options = list(
          `actions-box` = TRUE,
          `selected-text-format` = "count > 3",
          `deselect-all-text` = "Eliminar selecció",
          `select-all-text` = "Seleccionar totes",
          `none-selected-text` = "Selecciona una opció",
          `all-selected-text` = "Totes seleccionades",
          `count-selected-text` = "S'han seleccionat {0} tipus de punts d'aigua de xarxa d'un total de {1}",
          title = "Selecciona els punts d'aigua de xarxa"
        ),
        multiple = TRUE,
        width = "100%"
      )
    })

    ## Tipo de parámetro ----

    output$tab_param_type <- renderUI({

      if (id == "naturals") return(NULL)

      prettyCheckboxGroup(
        inputId = ns("param_type"),
        label = "Tipus de paràmetre:",
        choiceNames =  list("Micro", "Químic"),
        choiceValues = list("micro", "quimic"),
        selected = c("micro", "quimic"),
        status = "primary",
        inline = TRUE,
        icon = icon("check")
      )

    })


    ## Dataset tabla ----

    tab_data <- reactive({

      # Descripción de la font y objeto que usaremos más adelante

      font_descr <- ifelse(id == "naturals", "Font natural", "Font pública")

      ord_tab <- levels(raw_data$nom)

      wide_data <- raw_data |>
        dplyr::select(
          dplyr::any_of(c("punt_mostreig", "district_name", "area_name", "installation_name", "inspection_date", "param_descr", "param_id_text", "result_text")
          )
        ) |>
        tidyr::pivot_wider(names_from = param_id_text, values_from = result_text) |>
        dplyr::rename_all(~stringr::str_remove(.x, "_NA") |>
                            stringr::str_remove(stringr::fixed("\\d*_")))

      # Complete analysis filter

      vars_exc <- c("district_name", "area_name", "installation_name", "inspection_date", "punt_mostreig", "param_desc")

      if (input$tab_complete) {
        wide_data <- wide_data |>
          dplyr::filter(dplyr::if_all(-dplyr::any_of(vars_exc), ~ !is.na(.x)))
      }

      if (id == "publiques") {

        # District filter

        if (!is.null(input$district_select)) {
          wide_data <- wide_data |>
            dplyr::filter(district_name %in% input$district_select)
        }

        # Sample point type filter

        if (!is.null(input$punto_agua)) {

          wide_data <- wide_data |>
            dplyr::filter(punt_mostreig %in% input$punto_agua)

        }

      }

      # Parameter type

      quimic <- raw_data |>
        dplyr::distinct(tipus, param_id_text) |>
        dplyr::filter(tipus == "químic") |>
        dplyr::pull(param_id_text)

      micro <- raw_data |>
        dplyr::distinct(tipus, param_id_text) |>
        dplyr::filter(tipus == "micro") |>
        dplyr::pull(param_id_text)

      if ("micro" %in% input$param_type & !"quimic" %in% input$param_type) {

        wide_data <- wide_data |>
          dplyr::select(-dplyr::any_of(quimic))

      }

      if (!"micro" %in% input$param_type & "quimic" %in% input$param_type) {

        wide_data <- wide_data |>
          dplyr::select(-dplyr::any_of(micro))
      }

      # Filtro de selección de fonts

      if (!is.null(input$font_select)) {

        wide_data <- wide_data |>
          dplyr::filter(installation_name %in% input$font_select)

      }

      # Intervalo de búsqueda

      ## Último muestreo
      if (input$tab_date == "ultim") {

        wide_data <- wide_data |>
          dplyr::filter(inspection_date == max(inspection_date), .by = installation_name)

      }

      ## Intervalo de tiempo
      if (input$map_date == "periode") {

        if (!is.null(input$tab_date_interval_val)) {

          wide_data <- wide_data |>
            dplyr::filter(inspection_date >= input$tab_date_interval_val[1],
                          inspection_date <= input$tab_date_interval_val[2])

        }
      }


      # Arrange final result

      wide_data |>
        dplyr::mutate(inspection_date = as.Date(inspection_date)) |>
        dplyr::arrange(desc(inspection_date)) |>
        dplyr::mutate(inspection_date = format(inspection_date, "%d/%m/%Y")) |>
        dplyr::rename("Data mostreig" = "inspection_date",
                      {{font_descr}} := "installation_name") |>
        dplyr::rename_with(~ {

          cleaned <- .x |>
            stringr::str_replace("punt_mostreig", "Punt de mostreig") |>
            stringr::str_replace("district_name", "Districte") |>
            stringr::str_replace("param_descr", "descr") |>
            stringr::str_replace("area_name", "Zona d'abastament") |>
            stringr::str_remove(stringr::regex("^param_\\d*_?"))

          cleaned <- ifelse(cleaned == "", "param_na", cleaned)

          make.unique(cleaned, sep = "_")

        }) |>
        dplyr::select(-dplyr::starts_with("param_na")) |>
        dplyr::select(dplyr::any_of(c("Punt de mostreig", "Districte", "Zona d'abastament", "Font natural", "Font pública", "Data mostreig", "descr", ord_tab)))
    })

    ## Datatable output ----

    output$tab_output <- DT::renderDataTable({
      
      req(tab_data())
      
      dt_data <- tab_data()
      
      col_descr <- dt_data |> dplyr::pull(descr)
      
      # Muestras no aptas
      no_apt_cell <- raw_data |>
        dplyr::filter(no_aptitud == 1) |>
        dplyr::select(installation_name, inspection_date, nom, result_value) |>
        dplyr::mutate(samp_id = glue::glue("{installation_name}_{inspection_date}_{nom}"))
      
      # Muestras con incidencia
      incidence_cell <- raw_data |>
        dplyr::filter(incidence == 1) |>
        dplyr::select(installation_name, inspection_date, nom, result_value) |>
        dplyr::mutate(samp_id = glue::glue("{installation_name}_{inspection_date}_{nom}"))
      
      # Tabla
      dt_tab <- dt_data |>
        tidyr::pivot_longer(cols = -dplyr::any_of(c("Districte", "Punt de mostreig", "Font pública", "Font natural", "Data mostreig", "Zona d'abastament", "descr")),
                            names_to = "nom",
                            values_to = "result_value") |>
        dplyr::mutate(samp_id = glue::glue("{ifelse(id == 'naturals', `Font natural`, `Font pública`)}_{`Data mostreig`}_{nom}"),
                      result_value = dplyr::case_when(
                        !is.na(result_value) & samp_id %in% incidence_cell$samp_id ~ paste(result_value, "*"),
                        !is.na(result_value) & samp_id %in% no_apt_cell$samp_id ~ paste(result_value, "**"),
                        .default = as.character(result_value)
                      )) |>
        dplyr::select(-any_of(c("samp_id", "descr"))) |>
        tidyr::pivot_wider(names_from = nom, values_from = result_value)
      
      if (id == "publiques") {
        dt_tab <- dt_tab |>
          dplyr::arrange(`Punt de mostreig`)
      }
      
      # Datatable
      DT::datatable(
        dt_tab,
        rownames = FALSE,
        class = "stripe cell-border",
        caption = tags$caption(
          style = 'caption-side: bottom; text-align: left; font-size:90%; color: #555;',
          tags$span('*', ' Superació del valor paramètric segons la normativa aplicable'), tags$br(),
          tags$span('**', ' Superació del valor paramètric de no aptitud segons la normativa aplicable')
        ),
        extensions = c("FixedColumns"),
        options = list(
          searching = FALSE,
          pageLength  = 5,
          autoWidth = FALSE,
          language = list(url = '//cdn.datatables.net/plug-ins/1.10.11/i18n/Catalan.json'),
          scrollX = TRUE,
          fixedColumns = list(leftColumns = 0),  # <-- aquí no se fija ninguna columna
          columnDefs = list(list(targets = "_all", class = "dt-center")),
          initComplete = JS(
            sprintf(
              "function(settings, json) {
      var tooltips = %s;
      var header = $(this.api().table().header());
      header.find('th').each(function(i) {
        if (i > 1) {
          $(this).attr('title', tooltips[i]);
        }
      });
    }",
              jsonlite::toJSON(col_descr)
            )
          )
        )
      )
    })

    ## Descarga Excel ----

    observeEvent(input$tab_excel, {
      showModal(
        modalDialog(
          title = tagList("Descarregar"),
          size = "m",
          prettyRadioButtons(
            inputId = ns("output_type"),
            label = strong("Selecciona un format"),
            choices = c("📊 Excel (xlsx)" = "xlsx", "📄 Comes (csv)" = "csv"),
            status = "primary",
            bigger = TRUE,
            inline = TRUE
          ),
          footer = tagList(
            downloadButton(ns("excel_download"), "Descarregar", class = "btn-warning"),
            modalButton("❌ Cancel·lar")
          ),
          easyClose = TRUE,
          fade = TRUE
        )
      )
    })

    output$excel_download <- downloadHandler(

      filename = function() {
        paste0("dades_fonts", Sys.Date(), ".", input$output_type)
      },

      content = function(file) {

        excel_data <- tab_data()

        # Muestras no aptas
        no_apt_cell <- raw_data |>
          dplyr::filter(no_aptitud == 1) |>
          dplyr::select(installation_name, inspection_date, nom, result_value) |>
          dplyr::mutate(samp_id = glue::glue("{installation_name}_{inspection_date}_{nom}"))

        # Muestras con incidencia
        incidence_cell <- raw_data |>
          dplyr::filter(incidence == 1) |>
          dplyr::select(installation_name, inspection_date, nom, result_value) |>
          dplyr::mutate(samp_id = glue::glue("{installation_name}_{inspection_date}_{nom}"))

        ord_tab <- levels(raw_data$nom)

        # Tabla
        excel_tab <- excel_data |>
          tidyr::pivot_longer(cols = -dplyr::any_of(c("Districte", "Punt de mostreig", "Font pública", "Font natural", "Data mostreig", "Zona d'abastament", "descr")),
                              names_to = "nom",
                              values_to = "result_value") |>
          dplyr::mutate(samp_id = glue::glue("{ifelse(id == 'naturals', `Font natural`, `Font pública`)}_{`Data mostreig`}_{nom}"),
                        result_value = dplyr::case_when(
                          !is.na(result_value) & samp_id %in% incidence_cell$samp_id ~ paste(result_value, "*"),
                          !is.na(result_value) & samp_id %in% no_apt_cell$samp_id ~ paste(result_value, "**"),
                          .default = as.character(result_value)
                        )) |>
          dplyr::select(-any_of(c("samp_id", "descr"))) |>
          tidyr::pivot_wider(names_from = nom, values_from = result_value) |>
          dplyr::select(dplyr::any_of(c("Punt de mostreig", "Districte", "Zona d'abastament", "Font natural", "Font pública", "Data mostreig", "descr", ord_tab)))

        if (id == "publiques") {
          excel_tab <- excel_tab |>
            dplyr::arrange(`Punt de mostreig`)
        }


        # Descarga de los datos según tipo de archivo
        if (input$output_type == "xlsx") {

          # Crear un workbook y añadir las notas
          wb <- openxlsx::createWorkbook()
          openxlsx::addWorksheet(wb, "Dades")
          openxlsx::addWorksheet(wb, "Llegenda")

          # Escribir legenda
          leyenda <- data.frame(
            Símbol = c("*", "**"),
            Significat = c("Superació del valor paramètric segons la normativa aplicable", "Superació del valor paramètric de no aptitud segons la normativa aplicable"),
            stringsAsFactors = FALSE
          )
          openxlsx::writeData(wb, sheet = "Llegenda", x = leyenda, startRow = 1, colNames = TRUE)

          # Ajustar ancho de columnas
          openxlsx::setColWidths(wb, sheet = "Llegenda", cols = 1:2, widths = "auto")


          # Escribir los datos a partir de la tercera fila
          openxlsx::writeData(wb, sheet = "Dades", x = excel_tab, startRow = 1,
                              withFilter = TRUE, colNames = TRUE)

          openxlsx::saveWorkbook(wb, file, overwrite = TRUE)

        } else if (input$output_type == "csv") {

          # Crear texto de leyenda
          leyenda <- c(
            "\ufeffLlegenda:", # \ufeff al principio ayuda a Excel en Windows a reconocer el UTF-8
            "* = Superació del valor paramètric segons la normativa aplicable",
            "** = Superació del valor paramètric de no aptitud segons la normativa aplicable",
            "",  # Línea vacía para separar
            ""   # Otra línea vacía antes de los datos
          )

          # Usamos write_excel_csv de readr para mejor compatibilidad
          readr::write_lines(leyenda, file)

          readr::write_excel_csv(
            excel_tab |>
              dplyr::mutate(across(where(is.character),
                                   ~ iconv(., to = "UTF-8//TRANSLIT"))),
            na = "",
            file,
            append = TRUE,
            col_names = TRUE,
            delim = ","
          )

        }
      }
    )
  })
}
