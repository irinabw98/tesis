resumen_tolerancia <- function(base, minimo_repeticiones=2) {
  d<-datos_germinacion_validos(base); d<-d[d$momento_codigo=="TD4" & d$condicion=="Frio" & d$temperatura_evaluacion_C==10,]; if(!nrow(d))return(data.frame())
  splitg<-split(d,d$genotipo); do.call(rbind,lapply(splitg,function(z){p<-sum(z$germinadas_acumuladas)/sum(z$semillas_disponibles); nrep<-length(unique(z$repeticion)); se<-sqrt(p*(1-p)/sum(z$semillas_disponibles)); data.frame(genotipo=z$genotipo[1],estimacion=p,li=pmax(0,p-1.96*se),ls=pmin(1,p+1.96*se),repeticiones=nrep,n_valido=nrow(z),clasificacion_previa=if(nrep<minimo_repeticiones)"No clasificable" else NA_character_)}))
}

resumen_recuperacion <- function(base, minimo_repeticiones=2) {
  d<-datos_germinacion_validos(base,TRUE); d<-d[d$momento_codigo=="TD5" & d$condicion=="Frio",]; if(!nrow(d))return(data.frame())
  a<-d[d$temperatura_evaluacion_C==10,c("unidad_id","genotipo","repeticion","germinadas_acumuladas","semillas_disponibles")]; b<-d[d$temperatura_evaluacion_C==25,c("unidad_id","germinadas_acumuladas","semillas_disponibles")]; names(a)[4:5]<-c("g10","n10"); names(b)[2:3]<-c("g25","n25"); p<-merge(a,b,by="unidad_id"); if(!nrow(p))return(data.frame()); p$recuperacion<-p$g25/p$n25-p$g10/p$n10
  do.call(rbind,lapply(split(p,p$genotipo),function(z)data.frame(genotipo=z$genotipo[1],recuperacion_media=mean(z$recuperacion),se=stats::sd(z$recuperacion)/sqrt(nrow(z)),repeticiones=length(unique(z$repeticion)),pares=nrow(z),clasificacion_previa=if(length(unique(z$repeticion))<minimo_repeticiones)"No clasificable" else NA_character_)))
}

clasificar_tres_grupos <- function(tabla, columna, minimo_repeticiones=2) {
  if(!nrow(tabla))return(tabla); ok<-is.na(tabla$clasificacion_previa)&tabla$repeticiones>=minimo_repeticiones&is.finite(tabla[[columna]])
  tabla$clasificacion<-"No clasificable"; if(sum(ok)>=3){q<-stats::quantile(tabla[[columna]][ok],c(1/3,2/3),na.rm=TRUE); tabla$clasificacion[ok]<-ifelse(tabla[[columna]][ok]>=q[2],"Tolerante",ifelse(tabla[[columna]][ok]<=q[1],"Susceptible","Intermedio"))} else if(any(ok)) tabla$clasificacion[ok]<-"Intermedio"
  tabla$posicion<-NA_integer_; tabla$posicion[ok]<-rank(-tabla[[columna]][ok],ties.method="min"); tabla
}

clasificacion_inferencial_tolerancia <- function(base, minimo_repeticiones=2) {
  d<-datos_germinacion_validos(base);d<-d[d$condicion=="Frio"&d$momento_codigo=="TD4"&d$temperatura_evaluacion_C==10,]
  if(nrow(d)<30||length(unique(d$repeticion))<minimo_repeticiones||!requireNamespace("lme4",quietly=TRUE)||!requireNamespace("emmeans",quietly=TRUE))return(clasificar_tres_grupos(resumen_tolerancia(base,minimo_repeticiones),"estimacion",minimo_repeticiones))
  d$fallos<-d$semillas_disponibles-d$germinadas_acumuladas;d$repeticion<-factor(d$repeticion);d$bloque_grupo<-interaction(d$repeticion,d$bloque)
  fit<-tryCatch(suppressWarnings(lme4::glmer(cbind(germinadas_acumuladas,fallos)~genotipo+(1|repeticion)+(1|bloque_grupo),data=d,family=binomial)),error=function(e)NULL)
  if(is.null(fit))return(clasificar_tres_grupos(resumen_tolerancia(base,minimo_repeticiones),"estimacion",minimo_repeticiones))
  em<-as.data.frame(emmeans::emmeans(fit,~genotipo,type="response")); estcol<-intersect(c("prob","response"),names(em))[1]; names(em)[names(em)==estcol]<-"estimacion"
  ctr<-as.data.frame(emmeans::contrast(emmeans::emmeans(fit,~genotipo),"pairwise",adjust="tukey"));ord<-order(em$estimacion,decreasing=TRUE);best<-as.character(em$genotipo[ord[1]]);worst<-as.character(em$genotipo[ord[length(ord)]])
  p_between<-function(a,b){hit<-ctr$contrast%in%c(paste(a,b,sep=" - "),paste(b,a,sep=" - "));if(!any(hit))NA_real_ else ctr$p.value[which(hit)[1]]}
  em$clasificacion<-vapply(as.character(em$genotipo),function(g){pb<-p_between(g,best);pw<-p_between(g,worst);if(g==best&&is.finite(pw)&&pw<.05)return("Tolerante");if(g==worst&&is.finite(pb)&&pb<.05)return("Susceptible");if(is.finite(pb)&&pb>=.05&&is.finite(pw)&&pw<.05)return("Tolerante");if(is.finite(pw)&&pw>=.05&&is.finite(pb)&&pb<.05)return("Susceptible");"Intermedio"},character(1))
  reps<-aggregate(repeticion~genotipo,d,function(z)length(unique(z)));names(reps)[2]<-"repeticiones";em<-merge(em,reps,by="genotipo",all.x=TRUE);em$clasificacion[em$repeticiones<minimo_repeticiones]<-"No clasificable";em$posicion<-rank(-em$estimacion,ties.method="min");em$metodo<-"GLMM binomial + emmeans + Tukey";em
}

resumen_diferencia_control <- function(base){d<-datos_germinacion_validos(base);d<-d[(d$condicion=="Frio"&d$momento_codigo=="TD4")|(d$condicion=="Control"&d$momento_codigo=="TD3"),];if(!nrow(d))return(data.frame());a<-aggregate(cbind(germinadas_acumuladas,semillas_disponibles)~genotipo+condicion,d,sum);a$p<-a$germinadas_acumuladas/a$semillas_disponibles;w<-reshape(a[,c("genotipo","condicion","p")],idvar="genotipo",timevar="condicion",direction="wide");if(!all(c("p.Frio","p.Control")%in%names(w)))return(data.frame());w$diferencia_control<-w$p.Frio-w$p.Control;w}

resumen_biomasa_genotipo<-function(base){b<-base$BIOMASA;b<-b[is.finite(b$biomasa_seca_g),];if(!nrow(b))return(data.frame());aggregate(biomasa_seca_g~genotipo,b,mean)}

clasificacion_integral <- function(tolerancia, recuperacion, biomasa=data.frame(), diferencia=data.frame(), pesos=c(tolerancia=.4,diferencia_control=.2,recuperacion=.2,biomasa=.1,estabilidad=.1)) {
  if(!nrow(tolerancia))return(data.frame()); x<-tolerancia[,c("genotipo","estimacion","repeticiones")]; names(x)[2]<-"tolerancia"; if(nrow(recuperacion))x<-merge(x,recuperacion[,c("genotipo","recuperacion_media")],by="genotipo",all.x=TRUE) else x$recuperacion_media<-NA_real_
  scale01<-function(z){r<-range(z,na.rm=TRUE);if(!all(is.finite(r))||diff(r)==0)return(rep(.5,length(z)));(z-r[1])/diff(r)}
  if(nrow(diferencia))x<-merge(x,diferencia[,c("genotipo","diferencia_control")],by="genotipo",all.x=TRUE)else x$diferencia_control<-NA_real_
  if(nrow(biomasa))x<-merge(x,biomasa[,c("genotipo","biomasa_seca_g")],by="genotipo",all.x=TRUE)else x$biomasa_seca_g<-NA_real_
  disponibles<-c(tolerancia=TRUE,diferencia_control=any(is.finite(x$diferencia_control)),recuperacion=any(is.finite(x$recuperacion_media)),biomasa=any(is.finite(x$biomasa_seca_g)),estabilidad=TRUE)
  w<-pesos[names(disponibles)[disponibles]];w<-w/sum(w)
  x$puntaje<-w["tolerancia"]*scale01(x$tolerancia)+w["estabilidad"]*pmin(x$repeticiones/3,1)
  if("recuperacion"%in%names(w))x$puntaje<-x$puntaje+w["recuperacion"]*scale01(x$recuperacion_media)
  if("diferencia_control"%in%names(w))x$puntaje<-x$puntaje+w["diferencia_control"]*scale01(x$diferencia_control)
  if("biomasa"%in%names(w))x$puntaje<-x$puntaje+w["biomasa"]*scale01(x$biomasa_seca_g)
  x$componentes_usados<-paste(names(w),collapse=", ");x$componentes_no_disponibles<-paste(names(disponibles)[!disponibles],collapse=", ")
  x$clasificacion_previa<-ifelse(x$repeticiones<2,"No clasificable",NA_character_); clasificar_tres_grupos(x,"puntaje")
}
