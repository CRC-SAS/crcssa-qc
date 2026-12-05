
context("Tests unitarios para los tests de Rango Variable")
# testthat::test_dir('tests')
# testthat::test_file('tests/test.funciones_test_RV.R')



# -----------------------------------------------------------------------------#
# --- setup ----

setup({
  
  # ---------------------------------------------------------------------------#
  # --- PASO 1. Inicializar entorno ----
  
  # i. Borrar objetos existentes en el ambiente local
  rm(list = ls()); gc()
  
  # ii. Guardar estado actual del ambiente global
  env.estado.inicial <<- ls(.GlobalEnv)
  
  # iii. Configurar huso horario en UTC
  Sys.setenv(TZ = "UTC")
  
  # iv. Silenciar soft-deprecated warnings de librerias externas
  scoped_lifecycle_soft_deprecated_warnings_silence()
  
  # ----------------------------------------------------------------------------
  
  # ---------------------------------------------------------------------------#
  # --- PASO 2. Cargar paquetes/librerias ----
  
  # i. Cargar paquetes/librerias necesarios/as
  load_packages("testthat")
  
  # ----------------------------------------------------------------------------
  
  # ---------------------------------------------------------------------------#
  # --- PASO 3. Leer archivos YML de configuracion y parametros ----
  
  # i. Leer YML de configuracion
  config <<- load_conf()
  # ----------------------------------------------------------------------------
  
  # ---------------------------------------------------------------------------#
  # --- PASO 4. Cargar librerias propias ----
  
  # a) Carga de clases de uso general
  source(paste0(config$dir$lib, "FuncionesAjuste.R"), echo = FALSE)
  source(paste0(config$dir$lib, "FuncionesGenerales.R"), echo = FALSE)
  
  # b) Carga de codigo para controles de calidad
  source(paste0(config$dir$base, "lib/", "funciones_control_calidad.R"), echo = FALSE)
  source(paste0(config$dir$base, "lib/", "funciones_tests_RV.R"), echo = FALSE)
  
  # ----------------------------------------------------------------------------
  
  # ---------------------------------------------------------------------------#
  # --- PASO 5. Cargar datos ----
  
  # 1. Cargar datos de prueba
  datos.a.cargar <- c(
    paste0(config$dir$base, "tests/", "estacion.RData"), 
    paste0(config$dir$base, "tests/", "registros.pendientes.RData"), 
    paste0(config$dir$base, "tests/", "registros.historicos.RData")) 
  load_files(files = datos.a.cargar, env = parent.frame())
  
  # ----------------------------------------------------------------------------
  
  # ---------------------------------------------------------------------------#
  # --- PASO 6. Configurar futile.logger ----
  
  # 1. Set a higher threshold for tests (e.g., ERROR or FATAL)
  futile.logger::flog.threshold(futile.logger::ERROR)
  
  # ----------------------------------------------------------------------------
  
})

# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- teardown ----
teardown({
  
  # ---------------------------------------------------------------------------#
  # --- PASO 1. Limpiar entorno ----
  
  # i. Borrar objetos existentes en el ambiente local
  rm(list = ls()); gc()
  
  # ii. Guardar estado actual del ambiente global
  env.estado.final <- ls(.GlobalEnv)
  
  # iii. Borrar objetos agregados al ambiente global 
  # OBS:
  # 1. env.estado.inicial ya se borra porque está en .GlobalEnv
  # 2. env.estado.final se borra al finalizar teardown (su scope es local)
  rm(list = base::setdiff(env.estado.final, env.estado.inicial), envir = .GlobalEnv) 
  
  # iv. Liberar memoria
  base::gc()
  
  # ----------------------------------------------------------------------------
  
})
# ------------------------------------------------------------------------------



test_that("Test TestRangoVariable01", {
  
  sin.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.RV01 <- TestRangoVariable01(registros.pendientes = sin.errores,
                                         limites = config$params$RV01$lim.rango,
                                         min.dias = config$params$RV01$min.dias,
                                         ancho.ventana = config$params$RV01$ancho.ventana,
                                         min.datos.dia = config$params$RV01$min.datos.dia,
                                         registros.historicos = registros.historicos)
  expect_true(all(resultados.RV01$pasa_test.RV01), info = "Prueba datos reales")
  
  con.errores       <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id %in% names(config$params$RV01$lim.rango)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 49.0,
      variable_id == "tmin" ~ -39.0,
      variable_id == "tmed" ~ 49.1,
      variable_id == "td" ~ -39.1,
      variable_id == "pres_est" ~ 10008.4,
      variable_id == "pres_nm" ~ 18.9,
      variable_id == "hr" ~ 100,
      variable_id == "helio" ~ 20
    ) )
  resultados.RV01   <- TestRangoVariable01(registros.pendientes = con.errores,
                                           limites = config$params$RV01$lim.rango,
                                           min.dias = config$params$RV01$min.dias,
                                           ancho.ventana = config$params$RV01$ancho.ventana,
                                           min.datos.dia = config$params$RV01$min.datos.dia,
                                           registros.historicos = registros.historicos)
  expect_false(any(resultados.RV01$pasa_test.RV01), info = "Valores fuera de rango")
  
})


test_that("Test TestRangoVariable02", {
  
  sin.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.RV02 <- TestRangoVariable02(registros.pendientes = sin.errores,
                                         n.desviaciones.estandar = config$params$RV02$n.desviaciones.estandar,
                                         ancho.ventana = config$params$RV02$ancho.ventana,
                                         min.datos.dia = config$params$RV02$min.datos.dia,
                                         registros.historicos = registros.historicos)
  expect_true(all(resultados.RV02$pasa_test.RV02), info = "Prueba datos reales")
  
  # 119 parece ser un valor incorrecto para hr, pero pasa
  sin.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id == "hr") %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "hr" ~ 119
    ) )
  resultados.RV02 <- TestRangoVariable02(registros.pendientes = sin.errores,
                                         n.desviaciones.estandar = config$params$RV02$n.desviaciones.estandar,
                                         ancho.ventana = config$params$RV02$ancho.ventana,
                                         min.datos.dia = config$params$RV02$min.datos.dia,
                                         registros.historicos = registros.historicos)
  expect_true(all(resultados.RV02$pasa_test.RV02), info = "Max hr que pasa el test")
  
  con.errores       <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id %in% names(config$params$RV02$n.desviaciones.estandar)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 49.0,
      variable_id == "tmin" ~ -39.0,
      variable_id == "tmed" ~ 49.1,
      variable_id == "td" ~ -39.1,
      variable_id == "hr" ~ 120,
      variable_id == "pres_est" ~ 1070,
      variable_id == "pres_nm" ~ 1700
    ) )
  resultados.RV02   <- TestRangoVariable02(registros.pendientes = con.errores,
                                           n.desviaciones.estandar = config$params$RV02$n.desviaciones.estandar,
                                           ancho.ventana = config$params$RV02$ancho.ventana,
                                           min.datos.dia = config$params$RV02$min.datos.dia,
                                           registros.historicos = registros.historicos)
  expect_false(any(resultados.RV02$pasa_test.RV02), info = "Valores fuera de rango")
  
})


test_that("Test TestRangoVariable03", {
  
  sin.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.RV03 <- TestRangoVariable03(registros.pendientes = sin.errores,
                                         n.desviaciones.estandar = config$params$RV03$n.desviaciones.estandar,
                                         ancho.ventana = config$params$RV03$ancho.ventana,
                                         min.datos.dia = config$params$RV03$min.datos.dia,
                                         registros.historicos = registros.historicos)
  expect_true(all(resultados.RV03$pasa_test.RV03), info = "Prueba datos reales")
  
  # 119 parece ser un valor incorrecto para hr, pero pasa
  sin.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id == "hr") %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "hr" ~ 116
    ) )
  resultados.RV03   <- TestRangoVariable03(registros.pendientes = sin.errores,
                                           n.desviaciones.estandar = config$params$RV03$n.desviaciones.estandar,
                                           ancho.ventana = config$params$RV03$ancho.ventana,
                                           min.datos.dia = config$params$RV03$min.datos.dia,
                                           registros.historicos = registros.historicos)
  expect_true(all(resultados.RV03$pasa_test.RV03), info = "Max hr que pasa el test")
  
  con.errores       <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id %in% names(config$params$RV03$n.desviaciones.estandar)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 49.0,
      variable_id == "tmin" ~ -39.0,
      variable_id == "tmed" ~ 49.1,
      variable_id == "td" ~ -39.1,
      variable_id == "pres_est" ~ 10008.4,
      variable_id == "pres_nm" ~ 18.9,
      variable_id == "hr" ~ 117
    ) )
  resultados.RV03   <- TestRangoVariable03(registros.pendientes = con.errores,
                                           n.desviaciones.estandar = config$params$RV03$n.desviaciones.estandar,
                                           ancho.ventana = config$params$RV03$ancho.ventana,
                                           min.datos.dia = config$params$RV03$min.datos.dia,
                                           registros.historicos = registros.historicos)
  expect_false(any(resultados.RV03$pasa_test.RV03), info = "Valores fuera de rango")
  
})


test_that("Test TestRangoVariable04", {
  
  sin.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.RV04 <- TestRangoVariable04(registros.pendientes = sin.errores,
                                         estacion = estacion)
  expect_true(as.logical(resultados.RV04$pasa_test.RV04), info = "Prueba datos reales")
  
  sin.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id == "helio") %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "helio" ~ 12
    ) )
  resultados.RV04 <- TestRangoVariable04(registros.pendientes = sin.errores,
                                         estacion = estacion)
  expect_true(as.logical(resultados.RV04$pasa_test.RV04), info = "Max helio que pasa el test")
  
  con.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id == "helio") %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "helio" ~ 13
    ) )
  resultados.RV04   <- TestRangoVariable04(registros.pendientes = con.errores,
                                           estacion = estacion)
  expect_false(as.logical(resultados.RV04$pasa_test.RV04), info = "Valores fuera de rango")
  
})


test_that("Test TestRangoVariable05", {
  
  sin.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.RV05 <- TestRangoVariable05(registros.pendientes = sin.errores,
                                         umbral.dia.lluvioso = config$params$RV05$umbral.dia.lluvioso,
                                         factor.test = config$params$RV05$factor.test,
                                         min.datos.mes = config$params$RV05$min.datos.mes,
                                         registros.historicos = registros.historicos)
  expect_true(as.logical(resultados.RV05$pasa_test.RV05), info = "Prueba datos reales")
  
  con.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id == "prcp") %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "prcp" ~ 1000
    ) )
  resultados.RV05 <- TestRangoVariable05(registros.pendientes = con.errores,
                                         umbral.dia.lluvioso = config$params$RV05$umbral.dia.lluvioso,
                                         factor.test = config$params$RV05$factor.test,
                                         min.datos.mes = config$params$RV05$min.datos.mes,
                                         registros.historicos = registros.historicos)
  expect_false(as.logical(resultados.RV05$pasa_test.RV05), info = "Valores fuera de rango")
  
})


test_that("Test TestRangoVariable06", {
  
  sin.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.RV06 <- TestRangoVariable06(registros.pendientes = sin.errores,
                                         umbral.dia.lluvioso = config$params$RV06$umbral.dia.lluvioso,
                                         percentil.precipitacion = config$params$RV06$percentil.precipitacion,
                                         min.prop.valores.positivos = config$params$RV06$min.prop.valores.positivos,
                                         min.datos.mes = config$params$RV06$min.datos.mes,
                                         registros.historicos = registros.historicos)
  expect_true(is.na(as.logical(resultados.RV06$pasa_test.RV06)),
              info = "El ajuste gamma de octubre no permite el control")
  
  con.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id == "prcp") %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "prcp" ~ 1000
    ) )
  resultados.RV06 <- TestRangoVariable06(registros.pendientes = con.errores,
                                         umbral.dia.lluvioso = config$params$RV06$umbral.dia.lluvioso,
                                         percentil.precipitacion = config$params$RV06$percentil.precipitacion,
                                         min.prop.valores.positivos = config$params$RV06$min.prop.valores.positivos,
                                         min.datos.mes = config$params$RV06$min.datos.mes,
                                         registros.historicos = registros.historicos)
  expect_true(is.na(as.logical(resultados.RV06$pasa_test.RV06)),
              info = "El ajuste gamma de octubre no permite el control")
  
})


test_that("Test TestRangoVariable07", {
  
  sin.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.RV07 <- TestRangoVariable07(registros.pendientes = sin.errores,
                                         min.datos.mes = config$params$RV07$min.datos.mes,
                                         n.desviaciones.estandar= config$params$RV07$n.desviaciones.estandar,
                                         registros.historicos = registros.historicos)
  expect_true(all(resultados.RV07$pasa_test.RV07), info = "Prueba datos reales")
  
  con.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id %in% c("tmax", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 49.0,
      variable_id == "tmin" ~ -39.0
    ) )
  resultados.RV07 <- TestRangoVariable07(registros.pendientes = con.errores,
                                         min.datos.mes = config$params$RV07$min.datos.mes,
                                         n.desviaciones.estandar= config$params$RV07$n.desviaciones.estandar,
                                         registros.historicos = registros.historicos)
  expect_false(any(resultados.RV07$pasa_test.RV07), info = "Valores fuera de rango")
  
})

