
# mod_header.R

mod_header_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$head(
      tags$link(rel = "stylesheet", href = "www/CSS/style_cleaned_for_header.css")
    ),
    includeHTML("inst/app/www/HTML/header_shiny_full.html")
  )
}

mod_header_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # Sin lógica reactiva 
  })
}
