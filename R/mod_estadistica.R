mod_estadistica_ui<-function(id){ns<-NS(id);tagList(
  uiOutput(ns("elegibilidad")),radioButtons(ns("modo"),"Modo",c("Individual"="individual","Combinado"="combinado"),inline=TRUE),uiOutput(ns("selector_ui")),DTOutput(ns("diseno")),
  layout_columns(card(card_header("Germinación"),actionButton(ns("glmm"),"Ejecutar GLMM",class="btn-primary"),verbatimTextOutput(ns("glmm_estado"))),card(card_header("Biomasa"),selectInput(ns("variable"),"Variable",c("Biomasa seca"="biomasa_seca_g","Biomasa fresca"="biomasa_fresca_g","Humedad"="humedad_fraccion")),actionButton(ns("anova"),"Ejecutar ANOVA"),verbatimTextOutput(ns("anova_estado")))),
  downloadButton(ns("descargar"),"Descargar tablas y gráficos (.zip)"),h4("Descriptivos"),DTOutput(ns("descriptivos")),plotOutput(ns("curvas")),h4("Medias marginales"),DTOutput(ns("emmeans")),plotOutput(ns("emmeans_plot")),plotOutput(ns("diagnostico"))
)}
mod_estadistica_server<-function(id,fuente)moduleServer(id,function(input,output,session){
  elegibles<-reactive({req(fuente());fuente()$elegibilidad[fuente()$elegibilidad$elegible,,drop=FALSE]})
  output$elegibilidad<-renderUI({req(fuente());e<-fuente()$elegibilidad;div(class="alert alert-info",sprintf("%s de %s experimentos están disponibles. Los inválidos no se incluyen silenciosamente.",sum(e$elegible),nrow(e)))})
  output$selector_ui<-renderUI({req(elegibles());choices<-stats::setNames(elegibles()$archivo_id,paste(elegibles()$archivo,elegibles()$condicion));if(input$modo=="individual")selectInput(session$ns("seleccion"),"Experimento",choices=choices)else checkboxGroupInput(session$ns("seleccion"),"Experimentos a apilar",choices=choices,selected=unname(choices))})
  seleccion<-reactive({req(input$seleccion);if(input$modo=="individual")input$seleccion[1]else input$seleccion})
  base_sel<-reactive(filtrar_base_experimentos(fuente()$base,seleccion()))
  diseno<-reactive(resumen_diseno_seleccion(fuente()$elegibilidad,seleccion()))
  output$diseno<-renderDT({d<-fuente()$elegibilidad;d$Uso<-ifelse(d$archivo_id%in%seleccion(),"Incluido",ifelse(d$elegible,"No seleccionado","Excluido por calidad"));datatable(d[,c("archivo","repeticion","condicion","elegible","motivo","Uso")],options=list(dom='t',scrollX=TRUE),rownames=FALSE)})
  output$descriptivos<-renderDT(datatable(descriptivos_germinacion(base_sel()),options=list(scrollX=TRUE)))
  output$curvas<-renderPlot(grafico_curvas_germinacion(base_sel()))
  glmm<-eventReactive(input$glmm,ajustar_glmm_germinacion(base_sel()))
  output$glmm_estado<-renderText({req(glmm());d<-diseno();pref<-if(input$modo=="individual")"Análisis individual."else sprintf("Análisis combinado de %s experimentos.",d$n_experimentos);if(glmm()$ok)paste(pref,sprintf("Singular: %s. Sobredispersión: %.2f. %s",glmm()$singular,glmm()$sobredispersion,glmm()$formula))else paste(pref,"No se pudo ajustar:",glmm()$mensaje)})
  output$emmeans<-renderDT({req(glmm());datatable(glmm()$emmeans,options=list(scrollX=TRUE))});output$emmeans_plot<-renderPlot({req(glmm());grafico_emmeans(glmm()$emmeans)});output$diagnostico<-renderPlot({req(glmm());if(glmm()$ok)grafico_diagnostico_modelo(glmm()$modelo)})
  anova<-eventReactive(input$anova,ajustar_anova_biomasa(base_sel(),input$variable));output$anova_estado<-renderText({req(anova());if(anova()$ok)paste("Modelo ajustado:",anova()$formula)else anova()$mensaje})
  output$descargar<-downloadHandler(filename=function()paste0("Resultados_",if(input$modo=="individual")seleccion()[1]else"COMBINADOS",".zip"),content=function(f){g<-if(input$glmm>0)glmm()else list(ok=FALSE,emmeans=data.frame(),modelo=NULL,formula="No ejecutado");a<-if(input$anova>0)anova()else list(anova=data.frame());d<-diseno();exportar_paquete_resultados(list(EXPERIMENTOS_INCLUIDOS=d$incluidos,EXPERIMENTOS_EXCLUIDOS=d$excluidos,DESCRIPTIVOS=descriptivos_germinacion(base_sel()),EMMEANS=g$emmeans%||%data.frame(),ANOVA=a$anova%||%data.frame()),list(curvas_germinacion=grafico_curvas_germinacion(base_sel()),probabilidades_estimadas=grafico_emmeans(g$emmeans),diagnostico_modelo=if(isTRUE(g$ok))grafico_diagnostico_modelo(g$modelo)else NULL),list(modo=input$modo,experimentos=paste(seleccion(),collapse=", "),formula=g$formula%||%"No ejecutado",pares_frio_control=d$pares_completos,fecha=format(Sys.time(),"%Y-%m-%d %H:%M:%S")),f)})
  reactive(list(base=base_sel(),diseno=diseno(),seleccion=seleccion()))
})
