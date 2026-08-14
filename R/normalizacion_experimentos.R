agregar_origen <- function(d, exp, hoja) {
  d$archivo_id <- exp$archivo_id; d$archivo_origen <- exp$archivo_origen; d$condicion <- exp$informacion$condicion; d$hoja_origen <- hoja
  if (!"fila_origen" %in% names(d)) d$fila_origen <- seq_len(nrow(d)) + 1L
  d
}

normalizar_experimento <- function(exp) {
  info <- exp$informacion; d <- exp$datos_trabajo
  archivos <- data.frame(archivo_id = exp$archivo_id, archivo_origen = exp$archivo_origen, hash = exp$hash_sha256, formato = info$formato, repeticion = info$repeticion, condicion = info$condicion, temperatura_inicial_C = info$temperatura_inicial_C, stringsAsFactors = FALSE)
  unidades <- agregar_origen(d$UNIDADES, exp, "UNIDADES")
  tds <- intersect(c("TD1", "TD2", "TD3", "TD4"), names(d))
  observaciones <- do.call(rbind, lapply(seq_along(tds), function(i) {
    z <- agregar_origen(d[[tds[i]]], exp, tds[i]); z$momento_codigo <- tds[i]; z$evaluacion_n <- as.integer(sub("TD", "", tds[i])); z$temperatura_evaluacion_C <- info$temperatura_inicial_C; z$subunidad_id <- NA_character_; z
  }))
  division <- data.frame()
  if ("TD5_DIVISION" %in% names(d)) {
    wide <- agregar_origen(d$TD5_DIVISION, exp, "TD5_DIVISION")
    division <- data.frame(division_id = paste0("DIV-", wide$unidad_id), unidad_id = wide$unidad_id, repeticion = wide$repeticion, bloque = wide$bloque, genotipo = wide$genotipo, fecha_division = wide$fecha_division, semillas_disponibles_al_dividir_n = rowSums(cbind(wide$semillas_a_10C, wide$semillas_a_25C), na.rm = FALSE), semillas_asignadas_10C_n = wide$semillas_a_10C, semillas_asignadas_25C_n = wide$semillas_a_25C, estado_dato = wide$estado, observaciones = wide$observaciones, archivo_id = exp$archivo_id, archivo_origen = exp$archivo_origen, hoja_origen = "TD5_DIVISION", fila_origen = wide$fila_origen)
    ramas <- lapply(c("10C", "25C"), function(rama) data.frame(observacion_id = paste(wide$unidad_id, "TD5", rama, sep = "-"), unidad_id = wide$unidad_id, subunidad_id = paste(wide$unidad_id, rama, sep = "-"), repeticion = wide$repeticion, bloque = wide$bloque, posicion = wide$posicion, genotipo = wide$genotipo, fecha_evaluacion = wide$fecha_division, semillas_disponibles = wide[[paste0("semillas_a_", rama)]], germinadas_acumuladas = wide[[paste0("germinadas_", rama)]], momento_codigo = "TD5", evaluacion_n = 5L, temperatura_evaluacion_C = as.numeric(sub("C", "", rama)), estado = wide$estado, observaciones = wide$observaciones, archivo_id = exp$archivo_id, archivo_origen = exp$archivo_origen, condicion = "Frio", hoja_origen = "TD5_DIVISION", fila_origen = wide$fila_origen))
    observaciones <- rbind_fill(observaciones, do.call(rbind, ramas))
  }
  biomasa <- agregar_origen(d$PESOS_FINALES, exp, "PESOS_FINALES")
  biomasa$biomasa_fresca_g <- biomasa$peso_sobre_mas_fresco_g - biomasa$peso_sobre_g
  biomasa$biomasa_seca_g <- biomasa$peso_sobre_mas_seco_g - biomasa$peso_sobre_g
  biomasa$humedad_fraccion <- ifelse(biomasa$biomasa_fresca_g > 0, (biomasa$biomasa_fresca_g - biomasa$biomasa_seca_g) / biomasa$biomasa_fresca_g, NA_real_)
  list(ARCHIVOS_IMPORTADOS = archivos, UNIDADES_EXPERIMENTALES = unidades, OBSERVACIONES_GERMINACION = observaciones, DIVISION_FINAL = division, BIOMASA = biomasa)
}

rbind_fill <- function(...) {
  xs <- list(...); xs <- Filter(function(x) !is.null(x) && nrow(x), xs); if (!length(xs)) return(data.frame())
  cols <- unique(unlist(lapply(xs, names)))
  prototypes <- stats::setNames(lapply(cols, function(n) {
    candidates <- lapply(xs, function(x) if (n %in% names(x)) x[[n]] else NULL)
    candidates <- Filter(Negate(is.null), candidates)
    candidates[[which.max(vapply(candidates, function(z) any(!is.na(z)), logical(1)))]]
  }), cols)
  missing_value <- function(proto, n) {
    if (inherits(proto, "Date")) return(as.Date(rep(NA_character_, n)))
    if (is.character(proto)) return(rep(NA_character_, n))
    if (is.integer(proto)) return(rep(NA_integer_, n))
    if (is.numeric(proto)) return(rep(NA_real_, n))
    if (is.logical(proto)) return(rep(NA, n))
    rep(NA_character_, n)
  }
  xs <- lapply(xs, function(x) { for (n in setdiff(cols, names(x))) x[[n]] <- missing_value(prototypes[[n]], nrow(x)); x[cols] })
  do.call(rbind, xs)
}

combinar_normalizados <- function(experimentos, qc = data.frame(), historial = data.frame()) {
  n <- lapply(experimentos, normalizar_experimento)
  salida <- lapply(c("ARCHIVOS_IMPORTADOS", "UNIDADES_EXPERIMENTALES", "OBSERVACIONES_GERMINACION", "DIVISION_FINAL", "BIOMASA"), function(tab) do.call(rbind_fill, lapply(n, `[[`, tab)))
  names(salida) <- c("ARCHIVOS_IMPORTADOS", "UNIDADES_EXPERIMENTALES", "OBSERVACIONES_GERMINACION", "DIVISION_FINAL", "BIOMASA")
  if (!ncol(historial)) historial <- data.frame(
    cambio_id = character(), archivo_origen = character(), hoja_origen = character(), fila_origen = integer(),
    registro_id = character(), campo = character(), valor_original = character(), valor_corregido = character(),
    motivo_correccion = character(), usuario = character(), fecha_hora = character()
  )
  salida$HISTORIAL_CAMBIOS <- historial; salida$CONTROL_CALIDAD <- qc
  salida$DICCIONARIO <- data.frame(tabla = names(salida), descripcion = paste("Tabla", names(salida)))
  salida$METADATOS <- data.frame(campo = c("version", "fecha_exportacion", "n_experimentos"), valor = c("1.0", format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"), length(experimentos)))
  salida
}
