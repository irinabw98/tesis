leer_informacion <- function(path) {
  info <- readxl::read_excel(path, sheet = "INFORMACION", col_types = "text")
  if (!all(c("campo", "valor") %in% names(info))) stop("INFORMACION debe contener campo y valor.")
  values <- stats::setNames(as.list(info$valor), info$campo)
  list(
    formato = values$formato %||% NA_character_,
    repeticion = suppressWarnings(as.integer(values$repeticion)),
    condicion = normalizar_condicion(values$condicion),
    temperatura_inicial_C = suppressWarnings(as.numeric(values$temperatura_inicial_C)),
    archivo_historico = as.logical(values$archivo_historico),
    unidades_esperadas = suppressWarnings(as.integer(values$unidades_esperadas)),
    bloques_esperados = suppressWarnings(as.integer(values$bloques_esperados)),
    panos_por_bloque = suppressWarnings(as.integer(values$panos_por_bloque))
  )
}

`%||%` <- function(x, y) if (is.null(x) || !length(x)) y else x
normalizar_condicion <- function(x) ifelse(tolower(trimws(x)) %in% c("frio", "frío"), "Frio", ifelse(tolower(trimws(x)) == "control", "Control", NA_character_))

metadatos_nombre <- function(nombre) {
  m <- regexec("Repeticion[_ -]?([0-9]+)[_ -]?(Frio|Frío|Control)", basename(nombre), ignore.case = TRUE)
  hit <- regmatches(basename(nombre), m)[[1]]
  if (!length(hit)) return(list(repeticion = NA_integer_, condicion = NA_character_))
  list(repeticion = as.integer(hit[2]), condicion = normalizar_condicion(hit[3]))
}

importar_experimento <- function(path, nombre_original = basename(path)) {
  hojas <- readxl::excel_sheets(path)
  if (!"INFORMACION" %in% hojas) stop("Falta la hoja INFORMACION.")
  info <- leer_informacion(path)
  por_nombre <- metadatos_nombre(nombre_original)
  datos <- stats::setNames(lapply(hojas, function(h) as.data.frame(readxl::read_excel(path, sheet = h))), hojas)
  list(
    archivo_id = sprintf("%s-R%s", toupper(info$condicion), info$repeticion),
    archivo_origen = nombre_original,
    path_sesion = path,
    hash_sha256 = unname(tools::md5sum(path)),
    informacion = info,
    nombre_info = por_nombre,
    hojas = hojas,
    datos_originales = datos,
    datos_trabajo = datos
  )
}

importar_experimentos <- function(paths, nombres = basename(paths)) {
  valido <- !grepl("^~\\$", basename(nombres))
  paths <- paths[valido]; nombres <- nombres[valido]
  Map(importar_experimento, paths, nombres)
}

detectar_formato <- function(path) {
  hojas <- readxl::excel_sheets(path)
  if (all(c("ARCHIVOS_IMPORTADOS", "UNIDADES_EXPERIMENTALES", "OBSERVACIONES_GERMINACION") %in% hojas)) "base_larga" else "experimento_individual"
}

reimportar_base_larga <- function(path) {
  stopifnot(detectar_formato(path) == "base_larga")
  hojas <- readxl::excel_sheets(path)
  stats::setNames(lapply(hojas, function(h) as.data.frame(readxl::read_excel(path, sheet = h, guess_max = 1000000))), hojas)
}
