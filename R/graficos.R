grafico_curvas_germinacion <- function(base) {
  d <- datos_germinacion_validos(base)
  if (!nrow(d)) return(NULL)
  a <- aggregate(cbind(germinadas_acumuladas, semillas_disponibles) ~ condicion + momento_codigo, d, sum)
  a$proporcion <- a$germinadas_acumuladas / a$semillas_disponibles
  ggplot2::ggplot(a, ggplot2::aes(momento_codigo, proporcion, group=condicion, color=condicion)) +
    ggplot2::geom_line(linewidth=1) + ggplot2::geom_point(size=2) +
    ggplot2::scale_y_continuous(labels=scales::label_percent()) +
    ggplot2::labs(title="Curvas acumulativas de germinación", x="Momento", y="Germinación", color="Condición") + ggplot2::theme_minimal(base_size=12)
}

grafico_emmeans <- function(tabla) {
  if (!is.data.frame(tabla) || !nrow(tabla)) return(NULL)
  est <- intersect(c("prob","response","estimacion"),names(tabla))[1]
  li <- intersect(c("asymp.LCL","lower.CL","li"),names(tabla))[1]; ls <- intersect(c("asymp.UCL","upper.CL","ls"),names(tabla))[1]
  if (is.na(est)) return(NULL)
  p <- ggplot2::ggplot(tabla,ggplot2::aes(x=reorder(genotipo,.data[[est]]),y=.data[[est]])) + ggplot2::geom_point(color="#5B3F91") + ggplot2::coord_flip() + ggplot2::labs(title="Probabilidad estimada por genotipo",x="Genotipo",y="Probabilidad") + ggplot2::theme_minimal(base_size=11)
  if(!is.na(li)&&!is.na(ls))p<-p+ggplot2::geom_errorbar(ggplot2::aes(ymin=.data[[li]],ymax=.data[[ls]]),width=.15)
  p
}

grafico_diagnostico_modelo <- function(modelo) {
  if (is.null(modelo)) return(NULL)
  d<-data.frame(ajustado=stats::fitted(modelo),residuo=stats::residuals(modelo,type=if(inherits(modelo,"merMod"))"pearson"else"response"))
  ggplot2::ggplot(d,ggplot2::aes(ajustado,residuo))+ggplot2::geom_point(alpha=.45,color="#2C7FB8")+ggplot2::geom_hline(yintercept=0,linetype=2)+ggplot2::labs(title="Residuos versus valores ajustados",x="Valor ajustado",y="Residuo")+ggplot2::theme_minimal()
}

grafico_clasificacion <- function(tabla, valor, titulo) {
  if(!is.data.frame(tabla)||!nrow(tabla)||!valor%in%names(tabla))return(NULL)
  ggplot2::ggplot(tabla,ggplot2::aes(x=reorder(genotipo,.data[[valor]]),y=.data[[valor]],fill=clasificacion))+ggplot2::geom_col()+ggplot2::coord_flip()+ggplot2::scale_fill_manual(values=c(Tolerante="#2CA25F",Intermedio="#FEC44F",Susceptible="#DE2D26","No clasificable"="#969696"),drop=FALSE)+ggplot2::labs(title=titulo,x="Genotipo",y="Puntaje/estimación",fill="Clasificación")+ggplot2::theme_minimal(base_size=11)
}

guardar_grafico <- function(p,path,width=10,height=7) { if(is.null(p))return(FALSE);ggplot2::ggsave(path,p,width=width,height=height,dpi=300,bg="white");TRUE }

exportar_paquete_resultados <- function(tablas, graficos, metadatos, path) {
  dir <- tempfile("resultados_");dir.create(dir);on.exit(unlink(dir,recursive=TRUE,force=TRUE),add=TRUE)
  exportar_resultados(tablas,file.path(dir,"tablas_resultados.xlsx"))
  for(n in names(graficos))guardar_grafico(graficos[[n]],file.path(dir,paste0(n,".png")))
  writeLines(c("RESULTADOS REPRODUCIBLES",paste(names(metadatos),unlist(metadatos),sep=": "),"",capture.output(utils::sessionInfo())),file.path(dir,"metadatos_y_sesion.txt"),useBytes=TRUE)
  zip::zipr(path,list.files(dir,full.names=FALSE),root=dir,mode="mirror");invisible(path)
}
