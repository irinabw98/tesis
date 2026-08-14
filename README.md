# Tesis · Tolerancia al frío en maíz

Aplicación web en R/Shiny para importar, normalizar, validar, corregir y analizar datos experimentales de germinación y desarrollo temprano de líneas endocriadas de maíz.

> Estado: Etapa 1 en desarrollo. No contiene resultados científicos ni datos reales.

## Requisitos

- R 4.4 o posterior.
- RStudio es opcional.
- Paquetes: `shiny`, `bslib`, `DT`, `readxl`, `openxlsx`, `zip`, `testthat`, `lme4`, `emmeans`, `multcompView`, `ggplot2` y `renv`.

## Ejecución local

```r
install.packages("renv")
renv::restore()
shiny::runApp()
```

## Uso

1. Abrir **Carga y calidad** y seleccionar uno o varios XLSX individuales.
2. Revisar repetición, condición y cantidad de unidades detectadas desde `INFORMACION`.
3. Presionar **Validar** y consultar las incidencias por experimento.
4. Corregir únicamente con una justificación cuando corresponda.
5. Descargar el Excel de revisión, corregir o justificar cada incidencia y reimportarlo.
6. Descargar `Base_Larga_Corregida.xlsx` únicamente cuando el control de calidad esté desbloqueado.
7. Ejecutar los módulos estadísticos y descargar resultados o clasificaciones.

Cada módulo ofrece una descarga ZIP con tablas en XLSX, gráficos PNG a 300 dpi y metadatos reproducibles (fórmula, ponderaciones, fecha e información de sesión). Los gráficos sólo se generan cuando el análisis correspondiente dispone de resultados válidos.

Los experimentos se validan por separado. En **Análisis estadístico** se puede elegir modo individual o combinado. El combinado apila únicamente los experimentos válidos seleccionados y documenta los archivos excluidos. Las comparaciones Frío–Control requieren ambas condiciones válidas de la misma repetición.

El contrato detallado de los seis archivos oficiales está en `input_contract.md`. El importador no está limitado a tres repeticiones.

Un cero es una observación real. Una celda vacía no equivale a cero. Los estados admitidos incluyen Pendiente, Completo, Faltante, No realizado, Repetir, Excluir y No aplica.

## Estructura

- `app.R`: entrada de la aplicación.
- `R/`: módulos Shiny y lógica independiente.
- `tests/testthat/`: pruebas automatizadas.
- `inst/extdata/`: datos sintéticos y ejemplos, nunca datos originales.
- `reports/` y `templates/`: reportes y plantillas.

## Metodología

La germinación se modelará como respuesta binomial y las variables continuas mediante modelos compatibles con el diseño. La fórmula estadística definitiva se propondrá después de inspeccionar los datos y deberá aprobarse antes de implementarse. Los agrupamientos exploratorios no reemplazarán las comparaciones inferenciales.

## Publicación

El destino previsto es shinyapps.io o Posit Connect Cloud. No se almacenan credenciales en el repositorio. La configuración de despliegue y seguridad se completará en la Etapa 4.

## Privacidad

La aplicación pública debe aislar sesiones, limitar archivos, validar extensiones y eliminar temporales al finalizar. No deben subirse datos sensibles al repositorio.
