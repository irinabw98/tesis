mod_inicio_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "p-5 mb-4 bg-light rounded-3",
      div(
        class = "container-fluid py-4",
        h1(class = "display-5 fw-bold", "Datos confiables, análisis reproducibles"),
        p(
          class = "col-md-9 fs-5",
          "Archivos originales → Control de calidad → Corrección → Normalización → Base larga → Análisis estadístico → Reportes."
        ),
        actionButton(ns("comenzar"), "Comenzar", class = "btn-primary btn-lg")
      )
    ),
    layout_columns(
      card(card_header("Flujo de trabajo"), p("Importar → revisar → corregir → analizar → exportar.")),
      card(card_header("Cero no es faltante"), p("0 significa observado sin ocurrencias; una celda vacía indica ausencia de carga.")),
      card(card_header("Privacidad"), p("Los archivos se procesan en una sesión aislada y no se guardan permanentemente."))
    )
  )
}
