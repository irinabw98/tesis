# Diccionario de datos

El contrato canónico está definido en `R/esquema_datos.R`. Las tablas principales son `UNIDADES_EXPERIMENTALES`, `OBSERVACIONES_GERMINACION`, `DIVISION_FINAL`, `BIOMASA` e `HISTORIAL_CAMBIOS`.

Los conteos terminados en `_n` son enteros no negativos. Los ceros son valores observados y nunca se convierten en faltantes. Las fechas usan ISO 8601 al exportarse. Los identificadores son estables y no deben reutilizarse.

