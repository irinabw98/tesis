# Metodología estadística

Documento preliminar. No se fijará la fórmula final hasta inspeccionar el diseño y los archivos reales.

- Germinación: GLMM binomial con éxitos y denominador válido.
- Continuas: ANOVA o modelo alternativo según supuestos y diseño.
- Recuperación: comparación pareada entre subunidades derivadas del mismo paño.
- Clasificación: medias marginales, incertidumbre, comparaciones, estabilidad y suficiencia de datos.

## Reglas implementadas

- El análisis queda bloqueado mientras exista un error o advertencia sin corrección, exclusión o aceptación justificada.
- Germinación: `cbind(germinadas, disponibles - germinadas)` con enlace logit. Fórmula completa inicial: `genotipo * condicion + genotipo * momento + (1|repeticion) + (1|bloque dentro de repeticion y condicion) + (1|unidad)`.
- Si la fórmula completa falla, se intenta una fórmula simplificada y se informa cuál fue utilizada.
- Se reportan singularidad, sobredispersión y mensajes de convergencia. Los descriptivos permanecen disponibles si el modelo falla.
- Biomasa: modelo lineal con genotipo, condición, repetición, temperatura final y tejido; se muestra diagnóstico de normalidad de residuos cuando corresponde.
- Tolerancia: TD4 a 10 °C. Clasificación principal mediante GLMM, medias marginales y contrastes Tukey. Requiere al menos dos repeticiones.
- Recuperación: diferencia pareada entre ramas TD5 a 25 °C y 10 °C procedentes de la misma unidad.
- Clasificación integral: ponderaciones predeterminadas 40/20/20/10/10. Si un componente no está disponible, sus pesos se renormalizan y se documentan los componentes usados.

Las etiquetas no constituyen resultados definitivos hasta resolver las incidencias y aprobar científicamente el modelo con los datos completos.
