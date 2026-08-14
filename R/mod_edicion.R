mod_edicion_ui <- function(id) { ns <- NS(id); tagList(h3("Corrección"), p("Las ediciones conservan el valor original y se incorporarán al historial de cambios."), DTOutput(ns("tabla"))) }
mod_edicion_server <- function(id, imported, qc) moduleServer(id, function(input, output, session) {
  output$tabla <- renderDT({ req(imported()); datatable(imported()$datos[[1]], editable = TRUE, options = list(scrollX = TRUE)) })
})

