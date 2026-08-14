test_that("el bloqueo exige resolver errores y advertencias", {
  q<-data.frame(nivel=c("Error bloqueante","Advertencia"),accion=c("","Aceptar advertencia"),justificacion=c("","revisado"))
  e<-estado_desbloqueo(q);expect_false(e$desbloqueado);expect_equal(e$errores,1);expect_equal(e$advertencias,0)
  q$accion[1]<-"Corregido";q$justificacion[1]<-"valor comprobado";expect_true(estado_desbloqueo(q)$desbloqueado)
})

test_that("exporta y reimporta revisión individual sin renombrar hojas", {
  paths<-list.files(file.path(repo,"originales"),pattern="^Repeticion_1_(Frio|Control)[.]xlsx$",full.names=TRUE)
  exps<-importar_experimentos(paths);q<-validar_coleccion(exps);tmp<-tempfile(fileext=".xlsx")
  exportar_revision_individual(exps[[1]],q,tmp);expect_true(file.exists(tmp));hojas<-readxl::excel_sheets(tmp);expect_identical(hojas,exps[[1]]$hojas);expect_false(any(grepl("^EXP_",hojas)))
  v<-reimportar_revisiones_individuales(tmp,nombre_archivo_revision(exps[[1]]$archivo_origen),exps);expect_length(v$experimentos,2);expect_equal(nrow(v$decisiones),0)
})

test_that("calcula descriptivos y clasificaciones sin inventar faltantes", {
  paths<-list.files(file.path(repo,"originales"),pattern="^Repeticion_[12]_(Frio|Control)[.]xlsx$",full.names=TRUE)
  base<-combinar_normalizados(importar_experimentos(paths));d<-descriptivos_germinacion(base);expect_gt(nrow(d),0)
  tol<-clasificar_tres_grupos(resumen_tolerancia(base),"estimacion");rec<-clasificar_tres_grupos(resumen_recuperacion(base),"recuperacion_media")
  expect_true(all(tol$clasificacion%in%c("Tolerante","Intermedio","Susceptible","No clasificable")))
  integral<-clasificacion_integral(tol,rec);expect_true(all(grepl("diferencia_control",integral$componentes_no_disponibles)))
})

test_that("exporta tablas, gráficos y metadatos en un paquete reproducible", {
  paths<-list.files(file.path(repo,"originales"),pattern="^Repeticion_[12]_(Frio|Control)[.]xlsx$",full.names=TRUE)
  base<-combinar_normalizados(importar_experimentos(paths));tol<-clasificar_tres_grupos(resumen_tolerancia(base),"estimacion")
  tmp<-tempfile(fileext=".zip");exportar_paquete_resultados(list(TOLERANCIA=tol),list(tolerancia=grafico_clasificacion(tol,"estimacion","Tolerancia")),list(formula="prueba",fecha="2026-08-13"),tmp)
  contenido<-utils::unzip(tmp,list=TRUE)$Name
  expect_true(all(c("tablas_resultados.xlsx","tolerancia.png","metadatos_y_sesion.txt")%in%contenido))
  carpeta<-tempfile();dir.create(carpeta);utils::unzip(tmp,exdir=carpeta)
  expect_true("TOLERANCIA"%in%readxl::excel_sheets(file.path(carpeta,"tablas_resultados.xlsx")))
  expect_gt(file.info(file.path(carpeta,"tolerancia.png"))$size,1000)
})

test_that("un experimento inválido no bloquea los válidos", {
  paths<-list.files(file.path(repo,"originales"),pattern="^Repeticion_1_(Frio|Control)[.]xlsx$",full.names=TRUE)
  exps<-importar_experimentos(paths)
  q<-data.frame(archivo_id=exps[[2]]$archivo_id,archivo_origen=exps[[2]]$archivo_origen,hoja_origen="TD1",fila_origen=2,registro_id="x",campo="estado",nivel="Error bloqueante",codigo="PRUEBA",mensaje="inválido",aceptado=FALSE)
  e<-estado_por_experimento(exps,q);expect_equal(sum(e$elegible),1);validos<-e$archivo_id[e$elegible]
  base<-combinar_normalizados(exps,q);filtrada<-filtrar_base_experimentos(base,validos)
  expect_true(all(filtrada$ARCHIVOS_IMPORTADOS$archivo_id%in%validos));expect_false(any(filtrada$ARCHIVOS_IMPORTADOS$archivo_id==exps[[2]]$archivo_id))
  d<-resumen_diseno_seleccion(e,validos);expect_equal(d$n_experimentos,1);expect_false(d$permite_comparacion_frio_control)
})

test_that("detecta pares Frío-Control completos en el apilado", {
  paths<-list.files(file.path(repo,"originales"),pattern="^Repeticion_1_(Frio|Control)[.]xlsx$",full.names=TRUE);exps<-importar_experimentos(paths)
  e<-estado_por_experimento(exps,data.frame());d<-resumen_diseno_seleccion(e,e$archivo_id)
  expect_true(d$permite_comparacion_frio_control);expect_equal(d$pares_completos,1)
})
