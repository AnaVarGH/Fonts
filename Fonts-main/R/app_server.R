#' The application server-side
#'
#' @param input,output,session Internal parameters for {shiny}.
#'     DO NOT REMOVE.
#' @noRd
app_server <- function(input, output, session) {
  mod_header_server(id = "header")
  mod_fonts_map_server(id = "naturals")
  mod_fonts_tab_server(id = "naturals")
  mod_fonts_map_server(id = "publiques")
  mod_fonts_tab_server(id = "publiques")
}
