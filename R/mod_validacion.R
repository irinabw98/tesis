mod_validacion_ui <- function(id) { ns <- NS(id); tagList(h3("Control de calidad"), DTOutput(ns("tabla"))) }
mod_validacion_server <- function(id, imported) moduleServer(id, function(input, output, session) {
  qc <- reactive({ req(imported()); validar_datos(imported()$datos) })
  output$tabla <- renderDT({ datatable(qc(), options = list(scrollX = TRUE)) })
  qc
})

