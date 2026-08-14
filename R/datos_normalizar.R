normalizar_genotipo <- function(x) {
  y <- trimws(as.character(x))
  es_numero <- grepl("^[Ll]?[0-9]{1,3}$", y)
  y[es_numero] <- sprintf("L%03d", as.integer(sub("^[Ll]", "", y[es_numero], ignore.case = TRUE)))
  y
}

normalizar_decimal <- function(x) suppressWarnings(as.numeric(sub(",", ".", trimws(as.character(x)), fixed = TRUE)))

completar_esquema <- function(datos, tabla) {
  faltantes <- setdiff(ESQUEMAS[[tabla]], names(datos))
  for (col in faltantes) datos[[col]] <- NA
  datos[ESQUEMAS[[tabla]]]
}

