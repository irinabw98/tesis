estado_por_experimento <- function(experimentos, qc) {
  do.call(rbind,lapply(experimentos,function(e){
    z<-if(nrow(qc))qc[qc$archivo_id==e$archivo_id,,drop=FALSE]else qc;p<-incidencias_pendientes(z)
    data.frame(archivo_id=e$archivo_id,archivo=e$archivo_origen,repeticion=e$informacion$repeticion,condicion=e$informacion$condicion,unidades=nrow(e$datos_trabajo$UNIDADES),elegible=!nrow(p),errores=sum(p$nivel=="Error bloqueante"),advertencias=sum(p$nivel=="Advertencia"),motivo=if(!nrow(p))"Control de calidad aprobado"else paste0(sum(p$nivel=="Error bloqueante")," errores y ",sum(p$nivel=="Advertencia")," advertencias pendientes"),stringsAsFactors=FALSE)
  }))
}

filtrar_base_experimentos <- function(base, archivo_ids) {
  out<-base
  for(n in c("ARCHIVOS_IMPORTADOS","UNIDADES_EXPERIMENTALES","OBSERVACIONES_GERMINACION","DIVISION_FINAL","BIOMASA"))if(n%in%names(out)&&"archivo_id"%in%names(out[[n]]))out[[n]]<-out[[n]][out[[n]]$archivo_id%in%archivo_ids,,drop=FALSE]
  if("CONTROL_CALIDAD"%in%names(out)&&"archivo_id"%in%names(out$CONTROL_CALIDAD))out$CONTROL_CALIDAD<-out$CONTROL_CALIDAD[out$CONTROL_CALIDAD$archivo_id%in%archivo_ids,,drop=FALSE]
  out
}

resumen_diseno_seleccion <- function(estado, seleccion) {
  inc<-estado[estado$archivo_id%in%seleccion,,drop=FALSE];exc<-estado[!estado$archivo_id%in%seleccion,,drop=FALSE]
  pares<-if(nrow(inc))aggregate(condicion~repeticion,inc,function(x)all(c("Frio","Control")%in%x))else data.frame()
  list(incluidos=inc,excluidos=exc,n_experimentos=nrow(inc),n_repeticiones=length(unique(inc$repeticion)),frio=any(inc$condicion=="Frio"),control=any(inc$condicion=="Control"),pares_completos=if(nrow(pares))sum(pares$condicion)else 0,permite_comparacion_frio_control=if(nrow(pares))any(pares$condicion)else FALSE)
}
