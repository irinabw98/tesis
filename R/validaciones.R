hallazgo <- function(exp, hoja, fila, registro, campo, nivel, codigo, mensaje) data.frame(
  archivo_id = exp$archivo_id, archivo_origen = exp$archivo_origen, hoja_origen = hoja,
  fila_origen = fila, registro_id = as.character(registro), campo = campo, nivel = nivel,
  codigo = codigo, mensaje = mensaje, aceptado = FALSE, stringsAsFactors = FALSE
)

validar_experimento <- function(exp) {
  x <- exp$informacion; out <- list(); add <- function(z) out[[length(out) + 1L]] <<- z
  requeridas <- if (identical(x$condicion, "Frio")) c("INFORMACION", "UNIDADES", "TD1", "TD2", "TD3", "TD4", "TD5_DIVISION", "PESOS_FINALES") else c("INFORMACION", "UNIDADES", "TD1", "TD2", "TD3", "PESOS_FINALES")
  faltan <- setdiff(requeridas, exp$hojas)
  if (length(faltan)) add(hallazgo(exp, "", NA, exp$archivo_id, "hojas", "Error bloqueante", "HOJA_FALTANTE", paste("Faltan:", paste(faltan, collapse = ", "))))
  if (x$condicion == "Control" && any(c("TD4", "TD5_DIVISION") %in% exp$hojas)) add(hallazgo(exp, "", NA, exp$archivo_id, "hojas", "Error bloqueante", "CONTROL_CON_DIVISION", "Un Control no debe contener TD4 ni TD5_DIVISION."))
  if (!identical(x$repeticion, exp$nombre_info$repeticion) || !identical(x$condicion, exp$nombre_info$condicion)) add(hallazgo(exp, "INFORMACION", NA, exp$archivo_id, "archivo", "Error bloqueante", "NOMBRE_NO_COINCIDE", "El nombre no coincide con INFORMACION."))
  if ("UNIDADES" %in% exp$hojas) {
    u <- exp$datos_trabajo$UNIDADES
    if (nrow(u) != x$unidades_esperadas) add(hallazgo(exp, "UNIDADES", NA, exp$archivo_id, "unidad_id", "Error bloqueante", "UNIDADES_INCORRECTAS", sprintf("Se esperaban %s unidades y hay %s.", x$unidades_esperadas, nrow(u))))
    dup <- duplicated(u$unidad_id) | duplicated(u$unidad_id, fromLast = TRUE)
    if (any(dup)) add(hallazgo(exp, "UNIDADES", which(dup) + 1L, u$unidad_id[dup], "unidad_id", "Error bloqueante", "ID_DUPLICADO", "ID duplicado."))
    bloques <- table(u$bloque)
    malos <- names(bloques)[bloques != x$panos_por_bloque]
    if (length(malos)) add(hallazgo(exp, "UNIDADES", NA, exp$archivo_id, "bloque", "Error bloqueante", "PANOS_POR_BLOQUE", paste("Bloques con cantidad distinta de", x$panos_por_bloque, ":", paste(malos, collapse = ", "))))
    vacios <- is.na(u$genotipo) | trimws(u$genotipo) == ""
    if (any(vacios)) add(hallazgo(exp, "UNIDADES", which(vacios) + 1L, u$unidad_id[vacios], "genotipo", "Error bloqueante", "GENOTIPO_VACIO", "Genotipo vacío."))
  }
  for (td in intersect(c("TD1", "TD2", "TD3", "TD4"), exp$hojas)) {
    d <- exp$datos_trabajo[[td]]
    excluida <- !is.na(d$estado) & d$estado == "Excluir" & !is.na(d$observaciones) & nzchar(trimws(d$observaciones))
    bad <- !excluida & !is.na(d$germinadas_acumuladas) & !is.na(d$semillas_disponibles) & d$germinadas_acumuladas > d$semillas_disponibles
    if (any(bad)) add(hallazgo(exp, td, which(bad) + 1L, d$unidad_id[bad], "germinadas_acumuladas", "Error bloqueante", "GERMINACION_EXCESIVA", "Germinadas supera disponibles."))
    neg <- vapply(d, is.numeric, logical(1)); if (any(neg)) { rows <- apply(d[neg], 1, function(z) any(z < 0, na.rm = TRUE)); if (any(rows)) add(hallazgo(exp, td, which(rows) + 1L, d$unidad_id[rows], "conteos", "Error bloqueante", "CONTEO_NEGATIVO", "Hay conteos negativos.")) }
    revisar <- !is.na(d$estado) & d$estado %in% c("Revisar", "Pendiente", "Repetir")
    if (any(revisar)) add(hallazgo(exp, td, which(revisar) + 1L, d$unidad_id[revisar], "estado", "Advertencia", "ESTADO_NO_COMPLETO", paste("Estado:", d$estado[revisar])))
    excl_sin_motivo <- !is.na(d$estado) & d$estado == "Excluir" & (is.na(d$observaciones) | !nzchar(trimws(d$observaciones)))
    if(any(excl_sin_motivo)) add(hallazgo(exp,td,which(excl_sin_motivo)+1L,d$unidad_id[excl_sin_motivo],"observaciones","Error bloqueante","EXCLUSION_SIN_MOTIVO","Excluir requiere una justificación en observaciones."))
  }
  if ("PESOS_FINALES" %in% exp$hojas) {
    b <- exp$datos_trabajo$PESOS_FINALES
    excluida <- !is.na(b$estado) & b$estado == "Excluir" & !is.na(b$observaciones) & nzchar(trimws(b$observaciones))
    seco_mayor <- !excluida & !is.na(b$peso_sobre_mas_seco_g) & !is.na(b$peso_sobre_mas_fresco_g) & b$peso_sobre_mas_seco_g > b$peso_sobre_mas_fresco_g
    if (any(seco_mayor)) add(hallazgo(exp, "PESOS_FINALES", which(seco_mayor) + 1L, b$biomasa_id[seco_mayor], "peso_sobre_mas_seco_g", "Error bloqueante", "SECO_MAYOR_FRESCO", "El peso seco supera el fresco."))
    biomasa_neg <- !excluida & !is.na(b$peso_sobre_mas_seco_g) & !is.na(b$peso_sobre_g) & b$peso_sobre_mas_seco_g < b$peso_sobre_g
    if (any(biomasa_neg)) add(hallazgo(exp, "PESOS_FINALES", which(biomasa_neg) + 1L, b$biomasa_id[biomasa_neg], "peso_sobre_mas_seco_g", "Error bloqueante", "BIOMASA_SECA_NEGATIVA", "El peso seco total es menor que el sobre."))
  }
  if (!length(out)) return(data.frame())
  do.call(rbind, out)
}

validar_coleccion <- function(experimentos) {
  qc <- do.call(rbind, lapply(experimentos, validar_experimento))
  claves <- vapply(experimentos, `[[`, character(1), "archivo_id")
  if (anyDuplicated(claves)) {
    dup <- unique(claves[duplicated(claves)])
    extra <- do.call(rbind, lapply(dup, function(k) hallazgo(experimentos[[match(k, claves)]], "INFORMACION", NA, k, "archivo_id", "Error bloqueante", "EXPERIMENTO_DUPLICADO", "Hay dos archivos para la misma repetición y condición.")))
    qc <- rbind(qc, extra)
  }
  qc
}
