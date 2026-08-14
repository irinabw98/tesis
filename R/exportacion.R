exportar_base_larga <- function(base, path) {
  requeridas <- c("ARCHIVOS_IMPORTADOS", "UNIDADES_EXPERIMENTALES", "OBSERVACIONES_GERMINACION", "DIVISION_FINAL", "BIOMASA", "HISTORIAL_CAMBIOS", "CONTROL_CALIDAD", "DICCIONARIO", "METADATOS")
  stopifnot(all(requeridas %in% names(base)))
  wb <- openxlsx::createWorkbook()
  for (hoja in requeridas) {
    openxlsx::addWorksheet(wb, hoja)
    if (nrow(base[[hoja]])) openxlsx::writeDataTable(wb, hoja, base[[hoja]], tableStyle = "TableStyleMedium4") else openxlsx::writeData(wb, hoja, base[[hoja]], colNames = TRUE)
    openxlsx::freezePane(wb, hoja, firstRow = TRUE)
  }
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE)
  invisible(path)
}

exportar_resultados <- function(tablas, path) {
  wb<-openxlsx::createWorkbook();for(n in names(tablas)){openxlsx::addWorksheet(wb,substr(n,1,31));d<-tablas[[n]];if(is.data.frame(d)&&nrow(d))openxlsx::writeDataTable(wb,substr(n,1,31),d,tableStyle="TableStyleMedium4")else openxlsx::writeData(wb,substr(n,1,31),data.frame(mensaje="Sin resultados disponibles"))};openxlsx::saveWorkbook(wb,path,overwrite=TRUE);invisible(path)
}
