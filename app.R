options(shiny.maxRequestSize = 50 * 1024^2)

library(shiny)
library(bslib)
library(DT)

source_files <- list.files("R", pattern = "\\.[Rr]$", full.names = TRUE)
invisible(lapply(source_files, source, encoding = "UTF-8"))

ui <- page_navbar(
  title = "Tesis · Tolerancia al frío en maíz",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  nav_panel("Inicio", mod_inicio_ui("inicio")),
  nav_panel("Carga y calidad", mod_importacion_ui("importacion")),
  nav_panel("Análisis estadístico", mod_estadistica_ui("estadistica")),
  nav_panel("Tolerancia y clasificación", mod_clasificacion_ui("clasificacion")),
  nav_panel("Reportes", p("Las tablas se pueden exportar desde cada módulo; el reporte consolidado se incorporará después de aprobar los modelos."))
)

server <- function(input, output, session) {
  fuente <- mod_importacion_server("importacion")
  analisis <- mod_estadistica_server("estadistica", fuente)
  mod_clasificacion_server("clasificacion", reactive(list(base=analisis()$base,estado=list(desbloqueado=TRUE,mensaje="Selección válida"))))
}

shinyApp(ui, server)
