mod_importacion_ui <- function(id) {
  ns <- NS(id)
  tagList(
    layout_columns(
      card(card_header("1. Cargar originales"), fileInput(ns("archivos"), "Experimentos XLSX", accept=".xlsx", multiple=TRUE), actionButton(ns("validar"),"Validar",class="btn-primary")),
      card(card_header("2. Revisar"), selectInput(ns("archivo_revision"),"Archivo a revisar",choices=NULL), downloadButton(ns("revision"),"Descargar copia de revisión"), fileInput(ns("revision_corregida"),"Reimportar una o varias revisiones",accept=".xlsx",multiple=TRUE)),
      card(card_header("3. Desbloquear"), uiOutput(ns("estado")), downloadButton(ns("base_larga"),"Descargar base larga"))
    ),
    h4("Experimentos"), DTOutput(ns("resumen")), h4("Incidencias"), DTOutput(ns("incidencias"))
  )
}

mod_importacion_server <- function(id) moduleServer(id,function(input,output,session){
  originales<-reactive({req(input$archivos);importar_experimentos(input$archivos$datapath,input$archivos$name)})
  observeEvent(originales(),{updateSelectInput(session,"archivo_revision",choices=stats::setNames(vapply(originales(),`[[`,character(1),"archivo_id"),vapply(originales(),`[[`,character(1),"archivo_origen")))})
  revisado<-reactive({req(originales());if(is.null(input$revision_corregida))list(experimentos=originales(),decisiones=data.frame(),historial=data.frame())else reimportar_revisiones_individuales(input$revision_corregida$datapath,input$revision_corregida$name,originales())})
  qc_actual<-reactive({
    q<-validar_coleccion(revisado()$experimentos)
    dec<-revisado()$decisiones
    if(nrow(q)&&nrow(dec)){
      key<-paste(q$archivo_id,q$hoja_origen,q$fila_origen,q$codigo); kd<-paste(dec$archivo_id,dec$hoja_origen,dec$fila_origen,dec$codigo); m<-match(key,kd)
      q$accion<-dec$accion[m];q$justificacion<-dec$justificacion[m];q$usuario<-dec$usuario[m]
    }
    q
  })
  estado<-reactive(estado_desbloqueo(qc_actual()))
  base<-reactive(combinar_normalizados(revisado()$experimentos,qc_actual(),revisado()$historial))
  elegibilidad<-reactive(estado_por_experimento(revisado()$experimentos,qc_actual()))
  output$estado<-renderUI({e<-estado();div(class=if(e$desbloqueado)"alert alert-success" else "alert alert-danger",e$mensaje)})
  output$resumen<-renderDT({q<-qc_actual();datatable(do.call(rbind,lapply(revisado()$experimentos,function(e){z<-q[q$archivo_id==e$archivo_id,,drop=FALSE];data.frame(Archivo=e$archivo_origen,Repeticion=e$informacion$repeticion,Condicion=e$informacion$condicion,Unidades=nrow(e$datos_trabajo$UNIDADES),Errores=sum(z$nivel=="Error bloqueante"),Advertencias=sum(z$nivel=="Advertencia"),Estado=ifelse(nrow(incidencias_pendientes(z)),"Revisar","Listo"))})),options=list(scrollX=TRUE),rownames=FALSE)})
  output$incidencias<-renderDT(datatable(qc_actual(),options=list(scrollX=TRUE),rownames=FALSE))
  revision_seleccionada<-reactive({req(input$archivo_revision);originales()[[match(input$archivo_revision,vapply(originales(),`[[`,character(1),"archivo_id"))]]})
  output$revision<-downloadHandler(filename=function()nombre_archivo_revision(revision_seleccionada()$archivo_origen),content=function(f)exportar_revision_individual(revision_seleccionada(),validar_coleccion(originales()),f))
  output$base_larga<-downloadHandler(filename=function()"Base_Larga_Corregida.xlsx",content=function(f){if(!estado()$desbloqueado)stop("Quedan incidencias pendientes.");exportar_base_larga(base(),f)})
  reactive(list(base=base(),qc=qc_actual(),estado=estado(),elegibilidad=elegibilidad()))
})
