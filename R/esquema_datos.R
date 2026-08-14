TABLAS_TESIS <- c("UNIDADES_EXPERIMENTALES", "OBSERVACIONES_GERMINACION", "DIVISION_FINAL", "BIOMASA", "HISTORIAL_CAMBIOS")

ESQUEMAS <- list(
  UNIDADES_EXPERIMENTALES = c("unidad_id", "experimento_id", "campaña", "condicion_inicial", "temperatura_inicial_C", "repeticion", "bloque_incompleto", "orden_en_bolsa", "genotipo", "duplicado_intencional", "motivo_duplicacion", "semillas_sembradas_n", "peso_inicial_semillas_g", "fecha_siembra", "estado_unidad", "motivo_estado", "observaciones"),
  OBSERVACIONES_GERMINACION = c("observacion_id", "unidad_id", "subunidad_id", "condicion_inicial", "repeticion", "bloque_incompleto", "genotipo", "evaluacion_n", "momento_codigo", "fecha_evaluacion", "dias_desde_siembra", "temperatura_inicial_C", "temperatura_evaluacion_C", "temperatura_recuperacion_C", "semillas_disponibles_n", "semillas_descartadas_desde_evaluacion_anterior_n", "semillas_descartadas_acumuladas_n", "germinadas_acumuladas_n", "no_germinadas_disponibles_n", "radicula_visible_menor_0_5cm_n", "radicula_0_5_a_menor_1cm_n", "radicula_mayor_igual_1cm_n", "plantula_visible_menor_0_5cm_n", "plantula_0_5_a_menor_1cm_n", "plantula_mayor_igual_1cm_n", "estado_dato", "motivo_estado", "observaciones", "control_calidad"),
  DIVISION_FINAL = c("division_id", "unidad_id", "repeticion", "bloque_incompleto", "genotipo", "fecha_division", "semillas_disponibles_al_dividir_n", "semillas_asignadas_10C_n", "semillas_asignadas_25C_n", "criterio_reparto", "estado_dato", "observaciones", "control_calidad"),
  BIOMASA = c("biomasa_id", "unidad_id", "subunidad_id", "temperatura_final_C", "tejido", "peso_sobre_g", "peso_sobre_mas_fresco_g", "peso_sobre_mas_seco_g", "biomasa_fresca_g", "biomasa_seca_g", "humedad_fraccion", "estado_dato", "motivo_estado", "observaciones", "control_calidad"),
  HISTORIAL_CAMBIOS = c("cambio_id", "archivo_origen", "hoja_origen", "fila_origen", "registro_id", "campo", "valor_original", "valor_corregido", "motivo_correccion", "usuario", "fecha_hora")
)

tabla_vacia <- function(nombre) {
  stopifnot(nombre %in% names(ESQUEMAS))
  stats::setNames(as.data.frame(matrix(nrow = 0, ncol = length(ESQUEMAS[[nombre]]))), ESQUEMAS[[nombre]])
}

