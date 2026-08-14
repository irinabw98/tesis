datos_germinacion_validos <- function(base, incluir_td5 = FALSE) {
  d <- base$OBSERVACIONES_GERMINACION
  ok <- !is.na(d$germinadas_acumuladas) & !is.na(d$semillas_disponibles) & d$semillas_disponibles > 0 & d$germinadas_acumuladas >= 0 & d$germinadas_acumuladas <= d$semillas_disponibles
  if (!incluir_td5) ok <- ok & d$momento_codigo != "TD5"
  if ("estado" %in% names(d)) ok <- ok & !(d$estado %in% c("Excluir", "Pendiente", "Repetir"))
  d[ok, , drop = FALSE]
}

descriptivos_germinacion <- function(base) {
  d <- datos_germinacion_validos(base, TRUE); if (!nrow(d)) return(data.frame())
  d$proporcion <- d$germinadas_acumuladas / d$semillas_disponibles
  keys <- interaction(d$genotipo, d$condicion, d$repeticion, d$momento_codigo, drop = TRUE)
  do.call(rbind, lapply(split(d, keys), function(z) data.frame(genotipo=z$genotipo[1], condicion=z$condicion[1], repeticion=z$repeticion[1], momento=z$momento_codigo[1], n_valido=nrow(z), media=mean(z$proporcion), mediana=median(z$proporcion), sd=stats::sd(z$proporcion), se=stats::sd(z$proporcion)/sqrt(nrow(z)), minimo=min(z$proporcion), maximo=max(z$proporcion))))
}

ajustar_glmm_germinacion <- function(base, simplificar = TRUE) {
  if (!requireNamespace("lme4", quietly = TRUE)) return(list(ok=FALSE, mensaje="Falta instalar lme4.", descriptivos=descriptivos_germinacion(base)))
  d <- datos_germinacion_validos(base); if (nrow(d) < 30 || length(unique(d$genotipo)) < 2) return(list(ok=FALSE, mensaje="Datos insuficientes para GLMM.", descriptivos=descriptivos_germinacion(base)))
  d$fallos <- d$semillas_disponibles - d$germinadas_acumuladas
  d$unidad_id <- factor(d$unidad_id); d$repeticion <- factor(d$repeticion); d$bloque_grupo <- interaction(d$repeticion,d$condicion,d$bloque,drop=TRUE)
  completa <- cbind(germinadas_acumuladas, fallos) ~ genotipo * condicion + genotipo * momento_codigo + (1|repeticion) + (1|bloque_grupo) + (1|unidad_id)
  simple <- cbind(germinadas_acumuladas, fallos) ~ genotipo + condicion + momento_codigo + (1|repeticion) + (1|unidad_id)
  warns <- character(); fit <- tryCatch(withCallingHandlers(lme4::glmer(completa, data=d, family=binomial, control=lme4::glmerControl(optimizer="bobyqa")), warning=function(w){warns<<-c(warns,conditionMessage(w));invokeRestart("muffleWarning")}), error=function(e)e)
  usada <- completa
  if (inherits(fit,"error") && simplificar) { usada <- simple; fit <- tryCatch(lme4::glmer(simple,data=d,family=binomial),error=function(e)e) }
  if (inherits(fit,"error")) return(list(ok=FALSE,mensaje=conditionMessage(fit),formula=deparse(usada),descriptivos=descriptivos_germinacion(base)))
  dispersion <- sum(stats::residuals(fit,type="pearson")^2)/stats::df.residual(fit)
  emm <- if(requireNamespace("emmeans",quietly=TRUE)) tryCatch(as.data.frame(emmeans::emmeans(fit,~genotipo,type="response")),error=function(e)data.frame()) else data.frame()
  list(ok=TRUE,modelo=fit,formula=paste(deparse(usada),collapse=" "),singular=lme4::isSingular(fit),sobredispersion=dispersion,advertencias=unique(warns),emmeans=emm,descriptivos=descriptivos_germinacion(base))
}

ajustar_anova_biomasa <- function(base, variable="biomasa_seca_g") {
  d<-base$BIOMASA; if(!variable %in% names(d)) return(list(ok=FALSE,mensaje="Variable no disponible.")); d<-d[is.finite(d[[variable]]),]
  if(nrow(d)<10||length(unique(d$genotipo))<2)return(list(ok=FALSE,mensaje="Datos insuficientes."))
  fit<-stats::lm(stats::as.formula(paste(variable,"~ genotipo * condicion + factor(repeticion) + factor(temperatura_final_C) + tejido")),data=d)
  list(ok=TRUE,modelo=fit,anova=as.data.frame(stats::anova(fit)),residuos_shapiro=if(length(stats::residuals(fit))<=5000)stats::shapiro.test(stats::residuals(fit)) else NULL,formula=deparse(stats::formula(fit)))
}

