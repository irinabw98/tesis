test_that("importa los seis archivos y reconoce condición", {
  paths <- list.files(file.path(repo, "originales"), pattern = "^[^~].*\\.xlsx$", full.names = TRUE)
  exps <- importar_experimentos(paths)
  expect_length(exps, 6)
  expect_setequal(vapply(exps, function(x) x$informacion$condicion, character(1)), rep(c("Control", "Frio"), 3))
  expect_true(all(vapply(exps, function(x) nrow(x$datos_trabajo$UNIDADES) == 168, logical(1))))
})

test_that("valida hojas según condición", {
  frio <- importar_experimento(file.path(repo, "originales", "Repeticion_1_Frio.xlsx"))
  control <- importar_experimento(file.path(repo, "originales", "Repeticion_1_Control.xlsx"))
  expect_true(all(c("TD4", "TD5_DIVISION") %in% frio$hojas))
  expect_false(any(c("TD4", "TD5_DIVISION") %in% control$hojas))
  expect_false(any(validar_experimento(control)$codigo == "HOJA_FALTANTE"))
})

test_that("normaliza, combina, exporta y reimporta", {
  paths <- list.files(file.path(repo, "originales"), pattern = "^[^~].*\\.xlsx$", full.names = TRUE)
  exps <- importar_experimentos(paths)
  qc <- validar_coleccion(exps)
  base <- combinar_normalizados(exps, qc)
  expect_equal(nrow(base$UNIDADES_EXPERIMENTALES), 1008)
  expect_equal(nrow(base$OBSERVACIONES_GERMINACION), 4536)
  tmp <- tempfile(fileext = ".xlsx")
  exportar_base_larga(base, tmp)
  vuelta <- reimportar_base_larga(tmp)
  expect_equal(nrow(vuelta$UNIDADES_EXPERIMENTALES), nrow(base$UNIDADES_EXPERIMENTALES))
  expect_equal(vuelta$UNIDADES_EXPERIMENTALES$unidad_id, base$UNIDADES_EXPERIMENTALES$unidad_id)
})

test_that("los originales no cambian al procesarlos", {
  paths <- list.files(file.path(repo, "originales"), pattern = "^[^~].*\\.xlsx$", full.names = TRUE)
  antes <- tools::md5sum(paths)
  invisible(combinar_normalizados(importar_experimentos(paths)))
  despues <- tools::md5sum(paths)
  expect_equal(unname(antes), unname(despues))
})
