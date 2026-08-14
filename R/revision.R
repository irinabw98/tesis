incidencias_pendientes <- function(qc) {
  if (!nrow(qc)) return(qc)
  accion <- if ("accion" %in% names(qc)) trimws(as.character(qc$accion)) else rep("", nrow(qc))
  just <- if ("justificacion" %in% names(qc)) trimws(as.character(qc$justificacion)) else rep("", nrow(qc))
  resuelta <- accion %in% c("Corregido", "Excluir", "Aceptar advertencia") & nzchar(just)
  qc[!resuelta & qc$nivel %in% c("Error bloqueante", "Advertencia"), , drop = FALSE]
}

estado_desbloqueo <- function(qc) {
  pendientes <- incidencias_pendientes(qc)
  list(
    desbloqueado = !nrow(pendientes),
    errores = sum(pendientes$nivel == "Error bloqueante"),
    advertencias = sum(pendientes$nivel == "Advertencia"),
    mensaje = if (!nrow(pendientes)) "Base larga y análisis habilitados." else sprintf("Bloqueado: %s errores y %s advertencias pendientes.", sum(pendientes$nivel == "Error bloqueante"), sum(pendientes$nivel == "Advertencia"))
  )
}

exportar_revision <- function(experimentos, qc, path) {
  wb <- openxlsx::createWorkbook()
  rojo <- openxlsx::createStyle(fgFill = "#FFC7CE", fontColour = "#9C0006")
  amarillo <- openxlsx::createStyle(fgFill = "#FFEB9C", fontColour = "#9C6500")
  encabezado <- openxlsx::createStyle(fgFill = "#5B3F91", fontColour = "#FFFFFF", textDecoration = "bold")
  instrucciones <- data.frame(
    PASO = 1:6,
    INSTRUCCION = c("Las hojas EXP_* son copias de trabajo; los originales no se modifican.", "Rojo = error bloqueante; amarillo = advertencia.", "Corrija el valor en la copia o registre una decisión en CONTROL_CALIDAD.", "Toda acción requiere justificación.", "Acciones válidas: Corregido, Excluir, Aceptar advertencia.", "Reimporte este libro en la aplicación para validar nuevamente."), stringsAsFactors = FALSE
  )
  openxlsx::addWorksheet(wb, "INSTRUCCIONES"); openxlsx::writeData(wb, "INSTRUCCIONES", instrucciones); openxlsx::addStyle(wb, "INSTRUCCIONES", encabezado, rows = 1, cols = 1:2, gridExpand = TRUE)
  mapa <- list()
  for (exp in experimentos) for (hoja in exp$hojas) {
    nombre <- substr(paste0("EXP_", exp$archivo_id, "_", hoja), 1, 31)
    d <- exp$datos_trabajo[[hoja]]
    openxlsx::addWorksheet(wb, nombre); openxlsx::writeData(wb, nombre, d, keepNA = FALSE)
    openxlsx::addStyle(wb, nombre, encabezado, rows = 1, cols = seq_len(ncol(d)), gridExpand = TRUE)
    openxlsx::freezePane(wb, nombre, firstRow = TRUE); openxlsx::addFilter(wb, nombre, row = 1, cols = seq_len(ncol(d)))
    issues <- qc[qc$archivo_id == exp$archivo_id & qc$hoja_origen == hoja, , drop = FALSE]
    if (nrow(issues)) for (i in seq_len(nrow(issues))) {
      fila <- suppressWarnings(as.integer(issues$fila_origen[i])); col <- match(issues$campo[i], names(d))
      if (is.na(col) || issues$campo[i] == "conteos") col <- seq_len(ncol(d))
      if (!is.na(fila) && fila >= 2 && fila <= nrow(d) + 1) openxlsx::addStyle(wb, nombre, if (issues$nivel[i] == "Error bloqueante") rojo else amarillo, rows = fila, cols = col, gridExpand = TRUE, stack = TRUE)
    }
    mapa[[length(mapa) + 1L]] <- data.frame(nombre_hoja = nombre, archivo_id = exp$archivo_id, archivo_origen = exp$archivo_origen, hoja_origen = hoja, hash = exp$hash_sha256)
  }
  qc_out <- qc; qc_out$accion <- ""; qc_out$justificacion <- ""; qc_out$usuario <- ""; qc_out$fecha_resolucion <- ""
  openxlsx::addWorksheet(wb, "CONTROL_CALIDAD"); openxlsx::writeDataTable(wb, "CONTROL_CALIDAD", qc_out, tableStyle = "TableStyleMedium4")
  if (nrow(qc_out)) openxlsx::dataValidation(wb, "CONTROL_CALIDAD", cols = match("accion", names(qc_out)), rows = 2:(nrow(qc_out)+1), type = "list", value = '"Corregido,Excluir,Aceptar advertencia"')
  mapa <- do.call(rbind, mapa); openxlsx::addWorksheet(wb, "MAPA_ARCHIVOS"); openxlsx::writeDataTable(wb, "MAPA_ARCHIVOS", mapa)
  openxlsx::saveWorkbook(wb, path, overwrite = TRUE); invisible(path)
}

nombre_archivo_revision <- function(nombre_original) {
  ext <- tools::file_ext(nombre_original)
  base <- sub(paste0("\\.", ext, "$"), "", basename(nombre_original), ignore.case = TRUE)
  paste0(base, "_REVISION.", ext)
}

exportar_revision_individual <- function(exp, qc, path) {
  # Se parte de una copia binaria del archivo original y sólo se agregan
  # reglas visuales de formato condicional dentro de las hojas existentes.
  ok <- file.copy(exp$path_sesion, path, overwrite = TRUE)
  if (!ok) stop("No se pudo crear la copia de revisión.")
  issues <- qc[qc$archivo_id == exp$archivo_id, , drop = FALSE]
  if (!nrow(issues)) return(invisible(path))
  tmp <- tempfile("revision_xlsx_"); dir.create(tmp); on.exit(unlink(tmp, recursive=TRUE, force=TRUE), add=TRUE)
  utils::unzip(path, exdir=tmp)
  styles_path <- file.path(tmp,"xl","styles.xml"); styles <- paste(readLines(styles_path,warn=FALSE,encoding="UTF-8"),collapse="")
  dxfs <- paste0('<x:dxfs count="2">',
    '<x:dxf><x:font><x:color rgb="FF9C0006"/></x:font><x:fill><x:patternFill patternType="solid"><x:fgColor rgb="FFFFC7CE"/><x:bgColor indexed="64"/></x:patternFill></x:fill></x:dxf>',
    '<x:dxf><x:font><x:color rgb="FF9C6500"/></x:font><x:fill><x:patternFill patternType="solid"><x:fgColor rgb="FFFFEB9C"/><x:bgColor indexed="64"/></x:patternFill></x:fill></x:dxf></x:dxfs>')
  styles <- sub("</x:styleSheet>",paste0(dxfs,"</x:styleSheet>"),styles,fixed=TRUE);writeLines(styles,styles_path,useBytes=TRUE)
  for (hoja in intersect(unique(issues$hoja_origen), exp$hojas)) {
    sheet_n <- match(hoja,exp$hojas); sheet_path <- file.path(tmp,"xl","worksheets",paste0("sheet",sheet_n,".xml")); xml <- paste(readLines(sheet_path,warn=FALSE,encoding="UTF-8"),collapse="")
    z <- issues[issues$hoja_origen==hoja,,drop=FALSE]; refs <- list(rojo=character(),amarillo=character()); d <- exp$datos_trabajo[[hoja]]
    for(i in seq_len(nrow(z))){fila<-suppressWarnings(as.integer(z$fila_origen[i]));if(is.na(fila)||fila<2||fila>nrow(d)+1)next;col<-match(z$campo[i],names(d));if(is.na(col)||z$campo[i]=="conteos")col<-seq_len(ncol(d));cells<-paste0(openxlsx::int2col(col),fila);key<-if(z$nivel[i]=="Error bloqueante")"rojo"else"amarillo";refs[[key]]<-c(refs[[key]],cells)}
    rules <- ""; if(length(refs$rojo))rules<-paste0(rules,'<x:conditionalFormatting sqref="',paste(unique(refs$rojo),collapse=" "),'"><x:cfRule type="expression" dxfId="0" priority="1"><x:formula>TRUE</x:formula></x:cfRule></x:conditionalFormatting>');if(length(refs$amarillo))rules<-paste0(rules,'<x:conditionalFormatting sqref="',paste(unique(refs$amarillo),collapse=" "),'"><x:cfRule type="expression" dxfId="1" priority="2"><x:formula>TRUE</x:formula></x:cfRule></x:conditionalFormatting>')
    xml<-sub("</x:sheetData>",paste0("</x:sheetData>",rules),xml,fixed=TRUE);writeLines(xml,sheet_path,useBytes=TRUE)
  }
  rebuilt<-tempfile(fileext=".xlsx");zip::zipr(rebuilt,list.files(tmp,recursive=TRUE,all.files=TRUE,no..=TRUE),root=tmp,mode="mirror");file.copy(rebuilt,path,overwrite=TRUE)
  invisible(path)
}

reimportar_revisiones_individuales <- function(paths, nombres, originales) {
  exps <- originales; decisiones <- list(); historial <- list()
  for (k in seq_along(paths)) {
    hojas <- readxl::excel_sheets(paths[k]); info <- leer_informacion(paths[k]); archivo_id <- sprintf("%s-R%s",toupper(info$condicion),info$repeticion)
    idx <- match(archivo_id, vapply(exps, `[[`, character(1), "archivo_id")); if (is.na(idx)) stop(sprintf("No se cargó el original correspondiente a %s.", archivo_id))
    for (hoja in intersect(exps[[idx]]$hojas, hojas)) {
      editado <- as.data.frame(readxl::read_excel(paths[k], sheet = hoja, guess_max = 1000000)); original <- exps[[idx]]$datos_originales[[hoja]]
      comunes <- intersect(names(original), names(editado)); nr <- min(nrow(original), nrow(editado))
      for (campo in comunes) {
        a <- as.character(original[[campo]][seq_len(nr)]); b <- as.character(editado[[campo]][seq_len(nr)]); cambia <- !(is.na(a)&is.na(b))&(is.na(a)|is.na(b)|a!=b)
        if(any(cambia)) historial[[length(historial)+1L]] <- data.frame(cambio_id=paste0("CH-",length(historial)+1L,"-",seq_len(sum(cambia))),archivo_origen=exps[[idx]]$archivo_origen,hoja_origen=hoja,fila_origen=which(cambia)+1L,registro_id=if("unidad_id"%in%names(editado))editado$unidad_id[cambia]else if("biomasa_id"%in%names(editado))editado$biomasa_id[cambia]else NA,campo=campo,valor_original=a[cambia],valor_corregido=b[cambia],motivo_correccion=NA_character_,usuario=NA_character_,fecha_hora=format(Sys.time(),"%Y-%m-%dT%H:%M:%S%z"))
      }
      exps[[idx]]$datos_trabajo[[hoja]] <- editado
    }
  }
  list(experimentos=exps,decisiones=if(length(decisiones))do.call(rbind_fill,decisiones)else data.frame(),historial=if(length(historial))do.call(rbind,historial)else data.frame())
}

reimportar_revision <- function(path, originales) {
  hojas <- readxl::excel_sheets(path)
  if (!all(c("CONTROL_CALIDAD", "MAPA_ARCHIVOS") %in% hojas)) stop("No es un libro de revisión válido.")
  mapa <- as.data.frame(readxl::read_excel(path, sheet = "MAPA_ARCHIVOS"))
  qc <- as.data.frame(readxl::read_excel(path, sheet = "CONTROL_CALIDAD", guess_max = 1000000))
  historial <- list(); exps <- originales
  for (i in seq_len(nrow(mapa))) {
    idx <- match(mapa$archivo_id[i], vapply(exps, `[[`, character(1), "archivo_id")); if (is.na(idx)) next
    hoja <- mapa$hoja_origen[i]; editado <- as.data.frame(readxl::read_excel(path, sheet = mapa$nombre_hoja[i], guess_max = 1000000)); original <- exps[[idx]]$datos_originales[[hoja]]
    comunes <- intersect(names(original), names(editado)); nr <- min(nrow(original), nrow(editado))
    for (campo in comunes) {
      a <- as.character(original[[campo]][seq_len(nr)]); b <- as.character(editado[[campo]][seq_len(nr)]); cambia <- !(is.na(a) & is.na(b)) & (is.na(a) | is.na(b) | a != b)
      if (any(cambia)) historial[[length(historial)+1L]] <- data.frame(cambio_id = paste0("CH-", length(historial)+1L, "-", seq_len(sum(cambia))), archivo_origen = exps[[idx]]$archivo_origen, hoja_origen = hoja, fila_origen = which(cambia)+1L, registro_id = if ("unidad_id" %in% names(editado)) editado$unidad_id[cambia] else if ("biomasa_id" %in% names(editado)) editado$biomasa_id[cambia] else NA, campo = campo, valor_original = a[cambia], valor_corregido = b[cambia], motivo_correccion = NA_character_, usuario = NA_character_, fecha_hora = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"))
    }
    exps[[idx]]$datos_trabajo[[hoja]] <- editado
  }
  list(experimentos = exps, decisiones = qc, historial = if (length(historial)) do.call(rbind, historial) else data.frame())
}
