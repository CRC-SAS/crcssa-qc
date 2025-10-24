
context("Tests unitarios para los tests de Consistencia Temporal")
# testthat::test_dir('tests')
# testthat::test_file('tests/test.funciones_test_CT.R')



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
  load_packages(c("lubridate", "testthat"))
  
  # ----------------------------------------------------------------------------
  
  # ---------------------------------------------------------------------------#
  # --- PASO 3. Leer archivos YML de configuracion y parametros ----
  
  # i. Leer YML de configuracion
  config <<- load_conf()
  # ----------------------------------------------------------------------------
  
  # ---------------------------------------------------------------------------#
  # --- PASO 4. Cargar librerias propias ----
  
  # a) Carga de clases de uso general
  source(paste0(config$dir$lib, "FuncionesGenerales.R"), echo = FALSE)
  
  # b) Carga de codigo para controles de calidad
  source(paste0(config$dir$base, "lib/", "funciones_control_calidad.R"), echo = FALSE)
  source(paste0(config$dir$base, "lib/", "funciones_tests_CT.R"), echo = FALSE)
  
  # ----------------------------------------------------------------------------
  
  # ---------------------------------------------------------------------------#
  # --- PASO 5. Cargar datos ----
  
  # 1. Cargar datos de prueba
  datos.a.cargar <- c(
    paste0(config$dir$base, "tests/", "estacion.RData"), 
    paste0(config$dir$base, "tests/", "registros.pendientes.RData"), 
    paste0(config$dir$base, "tests/", "registros.historicos.RData"), 
    paste0(config$dir$base, "tests/", "registros.desechados.RData")) 
  load_files(files = datos.a.cargar, env = parent.frame())
  
  # 2. Generar datos completos para la estación
  registros.completos <<- registros.historicos %>% 
    dplyr::union(registros.pendientes) %>% 
    dplyr::union(registros.desechados)
  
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



test_that("Test TestContinuidadTemporal01", {
  
  sin.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha >= '2018-10-03' & fecha <= '2018-10-06') %>%
    dplyr::mutate(valor = base::ifelse(variable_id == "prcp", c(3,5,3,8), valor)) 
  resultados.CT01 <- TestContinuidadTemporal01(registros.pendientes = sin.errores,
                                               umbral.dia.lluvioso = config$params$CT01$umbral.dia.lluvioso,
                                               max.repetidos = config$params$CT01$max.repetidos,
                                               registros.historicos = registros.historicos)
  expect_true(all(resultados.CT01$pasa_test.CT01), info = "Prueba datos reales (prcp modificado)")
  
  con.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha >= '2018-10-03' & fecha <= '2018-10-05') %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.pendientes, fecha == '2018-10-03')$valor, 3)) %>%
    dplyr::mutate(valor = base::ifelse(variable_id == "prcp", 20, valor)) 
  resultados.CT01 <- TestContinuidadTemporal01(registros.pendientes = con.errores,
                                               umbral.dia.lluvioso = config$params$CT01$umbral.dia.lluvioso,
                                               max.repetidos = config$params$CT01$max.repetidos,
                                               registros.historicos = registros.historicos)
  expect_true(all(resultados.CT01$pasa_test.CT01), info = "Prueba max rep para TRUE")
  
  con.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha >= '2018-10-03' & fecha <= '2018-10-06') %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.pendientes, fecha == '2018-10-03')$valor, 4)) %>%
    dplyr::mutate(valor = base::ifelse(variable_id == "prcp", 20, valor)) 
  resultados.CT01 <- TestContinuidadTemporal01(registros.pendientes = con.errores,
                                               umbral.dia.lluvioso = config$params$CT01$umbral.dia.lluvioso,
                                               max.repetidos = config$params$CT01$max.repetidos,
                                               registros.historicos = registros.historicos)
  expect_false(any(resultados.CT01$pasa_test.CT01), info = "Prueba min rep para FALSE")
  
})


test_that("Test TestContinuidadTemporal02", {
  
  sin.errores     <- dplyr::filter(registros.pendientes, variable_id == "prcp") 
  resultados.CT02 <- TestContinuidadTemporal02(registros.pendientes = sin.errores,
                                               umbral.dia.lluvioso = config$params$CT02$umbral.dia.lluvioso,
                                               percentil.sec.larga = config$params$CT02$percentil.sec.larga,
                                               registros.historicos = registros.historicos)
  expect_true(all(resultados.CT02$pasa_test.CT02), info = "Prueba datos reales")
  
  sin.errores     <- registros.pendientes %>%
    dplyr::filter(variable_id == "prcp") %>% 
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "prcp" ~ 0.2
    ) )
  resultados.CT02 <- TestContinuidadTemporal02(registros.pendientes = sin.errores,
                                               umbral.dia.lluvioso = config$params$CT02$umbral.dia.lluvioso,
                                               percentil.sec.larga = config$params$CT02$percentil.sec.larga,
                                               registros.historicos = registros.historicos)
  expect_true(all(resultados.CT02$pasa_test.CT02), info = "Prueba prcp = 0.2 (día lluvioso)")
  
  con.errores     <- registros.pendientes %>%
    dplyr::filter(variable_id == "prcp") %>%  
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "prcp" ~ 0.1
    ) )
  resultados.CT02 <- TestContinuidadTemporal02(registros.pendientes = con.errores,
                                               umbral.dia.lluvioso = config$params$CT02$umbral.dia.lluvioso,
                                               percentil.sec.larga = config$params$CT02$percentil.sec.larga,
                                               registros.historicos = registros.historicos)
  expect_false(any(resultados.CT02$pasa_test.CT02), info = "Prueba prcp = 0.1 (día seco)")
  
})


test_that("Test TestContinuidadTemporal03", {
  
  sin.errores     <- dplyr::filter(registros.pendientes, fecha >= '2018-08-18' & fecha <= '2018-08-28') 
  resultados.CT03 <- TestContinuidadTemporal03(registros.pendientes = sin.errores,
                                               percentil.max.salto = config$params$CT03$percentil.max.salto,
                                               registros.historicos = registros.historicos)
  expect_true(all(resultados.CT03$pasa_test.CT03), info = "Prueba de valores reales!")
  
  sin.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-08-18') %>%
    dplyr::mutate(valor = dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor) %>%
    dplyr::filter(variable_id %in% names(config$params$CT03$percentil.max.salto)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ valor + 10,
      variable_id == "tmin" ~ valor + 10,
      variable_id == "tmed" ~ valor + 9,
      variable_id == "td" ~ valor + 11,
      variable_id == "pres_est" ~ valor + 14,
      variable_id == "pres_nm" ~ valor + 14,
      variable_id == "hr" ~ valor + 36
    ) )
  resultados.CT03 <- TestContinuidadTemporal03(registros.pendientes = sin.errores,
                                               percentil.max.salto = config$params$CT03$percentil.max.salto,
                                               registros.historicos = registros.historicos)
  expect_true(all(resultados.CT03$pasa_test.CT03), info = "Máxima diff para TRUE - saltos positivos")
  
  con.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-08-18') %>%
    dplyr::mutate(valor = dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor) %>%
    dplyr::filter(variable_id %in% names(config$params$CT03$percentil.max.salto)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ valor + 11,
      variable_id == "tmin" ~ valor + 11,
      variable_id == "tmed" ~ valor + 10,
      variable_id == "td" ~ valor + 12,
      variable_id == "pres_est" ~ valor + 15,
      variable_id == "pres_nm" ~ valor + 15,
      variable_id == "hr" ~ valor + 37
    ) )
  resultados.CT03 <- TestContinuidadTemporal03(registros.pendientes = con.errores,
                                               percentil.max.salto = config$params$CT03$percentil.max.salto,
                                               registros.historicos = registros.historicos)
  expect_false(any(resultados.CT03$pasa_test.CT03), info = "Mínima diff para FALSE - saltos positivos")
  
  sin.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-08-18') %>%
    dplyr::mutate(valor = dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor) %>%
    dplyr::filter(variable_id %in% names(config$params$CT03$percentil.max.salto)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ valor - 10,
      variable_id == "tmin" ~ valor - 10,
      variable_id == "tmed" ~ valor - 9,
      variable_id == "td" ~ valor - 11,
      variable_id == "pres_est" ~ valor - 14,
      variable_id == "pres_nm" ~ valor - 14,
      variable_id == "hr" ~ valor - 36
    ) )
  resultados.CT03 <- TestContinuidadTemporal03(registros.pendientes = sin.errores,
                                               percentil.max.salto = config$params$CT03$percentil.max.salto,
                                               registros.historicos = registros.historicos)
  expect_true(all(resultados.CT03$pasa_test.CT03), info = "Máxima diff para TRUE - saltos negativos")
  
  con.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-08-18') %>%
    dplyr::mutate(valor = dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor) %>%
    dplyr::filter(variable_id %in% names(config$params$CT03$percentil.max.salto)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ valor - 11,
      variable_id == "tmin" ~ valor - 11,
      variable_id == "tmed" ~ valor - 10,
      variable_id == "td" ~ valor - 12,
      variable_id == "pres_est" ~ valor - 15,
      variable_id == "pres_nm" ~ valor - 15,
      variable_id == "hr" ~ valor - 37
    ) )
  resultados.CT03 <- TestContinuidadTemporal03(registros.pendientes = con.errores,
                                               percentil.max.salto = config$params$CT03$percentil.max.salto,
                                               registros.historicos = registros.historicos)
  expect_false(any(resultados.CT03$pasa_test.CT03), info = "Mínima diff para FALSE - saltos negativos")
  
  con.errores     <- registros.pendientes %>%
    dplyr::filter(fecha >= '2018-08-18' & fecha <= '2018-08-22') %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor, 5)) %>%
    dplyr::filter(variable_id == "tmax") %>%
    dplyr::mutate(valor = dplyr::case_when(
      fecha == '2018-08-19' & variable_id == "tmax" ~ valor + 11,
      TRUE ~ valor
    ) )
  resultados.CT03 <- TestContinuidadTemporal03(registros.pendientes = con.errores,
                                               percentil.max.salto = config$params$CT03$percentil.max.salto,
                                               registros.historicos = registros.historicos)
  expect_equal(resultados.CT03$pasa_test.CT03, c(FALSE,FALSE,FALSE,TRUE,TRUE), 
               info = "Control de cantidad de registros marcados con FALSE")
  
})


test_that("Test TestContinuidadTemporal04", {
  
  sin.errores     <- registros.pendientes %>%
    dplyr::filter(fecha >= '2018-08-18' & fecha <= '2018-08-20') %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor, 3)) %>%
    dplyr::filter(variable_id %in% names(config$params$CT04$percentil.max.pico)) 
  resultados.CT04 <- TestContinuidadTemporal04(registros.pendientes = sin.errores,
                                               percentil.max.pico = config$params$CT04$percentil.max.pico,
                                               registros.historicos = registros.historicos)
  # Se deben excluir la primera y la última fecha. Esto porque el test usa
  # las funciones lag y lead en sus cálculos! Pero OJO: El test agrega la 
  # fecha 2028-08-17, que es la última en registros.historicos, pero la 
  # vuelve a excluir antes de retornar los resultados del test. Por lo tanto,
  # la única fecha a excluir es 2028-08-20.
  resultados.CT04 <- resultados.CT04 %>% dplyr::filter(fecha < '2018-08-20')
  expect_true(all(resultados.CT04$pasa_test.CT04), info = "Prueba de datos sin picos")
  
  con.errores     <- registros.pendientes %>%
    dplyr::filter(fecha >= '2018-08-18' & fecha <= '2018-08-20')  %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor, 3)) %>%
    dplyr::filter(variable_id %in% names(config$params$CT04$percentil.max.pico)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      fecha == '2018-08-19' & variable_id == "tmax" ~ valor + 10,
      fecha == '2018-08-19' & variable_id == "tmin" ~ valor + 10,
      fecha == '2018-08-19' & variable_id == "tmed" ~ valor + 9,
      fecha == '2018-08-19' & variable_id == "td" ~ valor + 11,
      fecha == '2018-08-19' & variable_id == "pres_est" ~ valor + 14,
      fecha == '2018-08-19' & variable_id == "pres_nm" ~ valor + 14,
      fecha == '2018-08-19' & variable_id == "hr" ~ valor + 36,
      TRUE ~ valor
    ) )
  resultados.CT04 <- TestContinuidadTemporal04(registros.pendientes = con.errores,
                                               percentil.max.pico = config$params$CT04$percentil.max.pico,
                                               registros.historicos = registros.historicos)
  # Se deben excluir la primera y la última fecha. Esto porque el test usa
  # las funciones lag y lead en sus cálculos! Pero OJO: El test agrega la 
  # fecha 2028-08-17, que es la última en registros.historicos, aunque la 
  # vuelve a excluir antes de retornar los resultados del test. Por lo tanto,
  # la única fecha a excluir es 2028-08-20. Además, el test debe fallar solo 
  # para la fecha 2018-08-19, que es la fecha en la cual se introdujo errores.
  resultados.CT04 <- resultados.CT04 %>% dplyr::filter(fecha == '2018-08-19')
  expect_false(any(resultados.CT04$pasa_test.CT04), info = "Prueba de datos con picos positivos")
  
  con.errores     <- registros.pendientes %>%
    dplyr::filter(fecha >= '2018-08-18' & fecha <= '2018-08-20')  %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor, 3)) %>%
    dplyr::filter(variable_id %in% names(config$params$CT04$percentil.max.pico)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      fecha == '2018-08-19' & variable_id == "tmax" ~ valor - 10,
      fecha == '2018-08-19' & variable_id == "tmin" ~ valor - 10,
      fecha == '2018-08-19' & variable_id == "tmed" ~ valor - 9,
      fecha == '2018-08-19' & variable_id == "td" ~ valor - 11,
      fecha == '2018-08-19' & variable_id == "pres_est" ~ valor - 14,
      fecha == '2018-08-19' & variable_id == "pres_nm" ~ valor - 14,
      fecha == '2018-08-19' & variable_id == "hr" ~ valor - 36,
      TRUE ~ valor
    ) )
  resultados.CT04 <- TestContinuidadTemporal04(registros.pendientes = con.errores,
                                               percentil.max.pico = config$params$CT04$percentil.max.pico,
                                               registros.historicos = registros.historicos)
  # Se deben excluir la primera y la última fecha. Esto porque el test usa
  # las funciones lag y lead en sus cálculos! Pero OJO: El test agrega la 
  # fecha 2028-08-17, que es la última en registros.historicos, aunque la 
  # vuelve a excluir antes de retornar los resultados del test. Por lo tanto,
  # la única fecha a excluir es 2028-08-20. Además, el test debe fallar solo 
  # para la fecha 2018-08-19, que es la fecha en la cual se introdujo errores.
  resultados.CT04 <- resultados.CT04 %>% dplyr::filter(fecha == '2018-08-19')
  expect_false(any(resultados.CT04$pasa_test.CT04), info = "Prueba de datos con picos negativos")
  
  con.errores     <- registros.pendientes %>%
    dplyr::filter(fecha >= '2018-08-18' & fecha <= '2018-08-22')  %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor, 5)) %>%
    dplyr::filter(variable_id %in% names(config$params$CT04$percentil.max.pico)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      fecha == '2018-08-19' & variable_id == "tmax" ~ valor - 10,
      fecha == '2018-08-19' & variable_id == "tmin" ~ valor - 10,
      fecha == '2018-08-19' & variable_id == "tmed" ~ valor - 9,
      fecha == '2018-08-19' & variable_id == "td" ~ valor - 11,
      fecha == '2018-08-19' & variable_id == "pres_est" ~ valor - 14,
      fecha == '2018-08-19' & variable_id == "pres_nm" ~ valor - 14,
      fecha == '2018-08-19' & variable_id == "hr" ~ valor - 36,
      TRUE ~ valor
    ) )
  resultados.CT04 <- TestContinuidadTemporal04(registros.pendientes = con.errores,
                                               percentil.max.pico = config$params$CT04$percentil.max.pico,
                                               registros.historicos = registros.historicos)
  # Se deben excluir la primera y la última fecha. Esto porque el test usa
  # las funciones lag y lead en sus cálculos! Pero OJO: El test agrega la 
  # fecha 2028-08-17, que es la última en registros.historicos, aunque la 
  # vuelve a excluir antes de retornar los resultados del test. Por lo tanto,
  # la única fecha a excluir es 2028-08-20. Además, el test debe fallar solo 
  # para la fecha 2018-08-19, que es la fecha en la cual se introdujo errores.
  resultados.CT04 <- resultados.CT04 %>% dplyr::filter(fecha == '2018-08-19')
  expect_false(any(resultados.CT04$pasa_test.CT04),
               info = "Control de cantidad de registros marcados con FALSE")
  
})


test_that("Test TestContinuidadTemporal05", {
  
  sin.errores     <- registros.pendientes %>%
    dplyr::filter(fecha >= '2018-08-18' & fecha <= '2018-08-22')  %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor, 5)) %>%
    dplyr::filter(variable_id %in% names(config$params$CT05$parametros)) 
  resultados.CT05 <- TestContinuidadTemporal05(registros.pendientes = sin.errores,
                                               parametros = config$params$CT05$parametros,
                                               ancho.ventana = config$params$CT05$ancho.ventana,
                                               registros.completos = registros.completos)
  expect_true(all(resultados.CT05$pasa_test.CT05), info = "Prueba de datos sin picos")
  
  con.errores     <- registros.pendientes %>%
    dplyr::filter(fecha >= '2018-08-18' & fecha <= '2018-08-22')  %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor, 5)) %>%
    dplyr::filter(variable_id %in% names(config$params$CT05$parametros)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      fecha == '2018-08-20' & variable_id == "tmax" ~ valor + 5,
      fecha == '2018-08-20' & variable_id == "tmin" ~ valor + 5,
      fecha == '2018-08-20' & variable_id == "tmed" ~ valor + 5,
      fecha == '2018-08-20' & variable_id == "td" ~ valor + 5,
      fecha == '2018-08-20' & variable_id == "pres_est" ~ valor + 5,
      fecha == '2018-08-20' & variable_id == "pres_nm" ~ valor + 5,
      fecha == '2018-08-20' & variable_id == "hr" ~ valor + 5,
      TRUE ~ valor
    ) )
  resultados.CT05 <- TestContinuidadTemporal05(registros.pendientes = con.errores,
                                               parametros = config$params$CT05$parametros,
                                               ancho.ventana = config$params$CT05$ancho.ventana,
                                               registros.completos = registros.completos)
  resultados.CT05 <- resultados.CT05 %>% dplyr::filter(fecha == '2018-08-20')
  expect_false(any(resultados.CT05$pasa_test.CT05), info = "Prueba de datos con picos positivos")
  
  con.errores     <- registros.pendientes %>%
    dplyr::filter(fecha >= '2018-08-18' & fecha <= '2018-08-22')  %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor, 5)) %>%
    dplyr::filter(variable_id %in% names(config$params$CT05$parametros)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      fecha == '2018-08-20' & variable_id == "tmax" ~ valor - 5,
      fecha == '2018-08-20' & variable_id == "tmin" ~ valor - 5,
      fecha == '2018-08-20' & variable_id == "tmed" ~ valor - 5,
      fecha == '2018-08-20' & variable_id == "td" ~ valor - 5,
      fecha == '2018-08-20' & variable_id == "pres_est" ~ valor - 5,
      fecha == '2018-08-20' & variable_id == "pres_nm" ~ valor - 5,
      fecha == '2018-08-20' & variable_id == "hr" ~ valor - 5,
      TRUE ~ valor
    ) )
  resultados.CT05 <- TestContinuidadTemporal05(registros.pendientes = con.errores,
                                               parametros = config$params$CT05$parametros,
                                               ancho.ventana = config$params$CT05$ancho.ventana,
                                               registros.completos = registros.completos)
  resultados.CT05 <- resultados.CT05 %>% dplyr::filter(fecha == '2018-08-20')
  expect_false(any(resultados.CT05$pasa_test.CT05), info = "Prueba de datos con picos negativos")
  
})


test_that("Test TestContinuidadTemporal06", {
  
  sin.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha < '2018-10-18' & variable_id %in% names(config$params$CT06$parametros))
  resultados.CT06 <- TestContinuidadTemporal06(estacion = estacion,
                                               registros.pendientes = sin.errores,
                                               parametros = config$params$CT06$parametros,
                                               metodos.calculo = config$params$CT06$metodos.calculo,
                                               meses.a.agregar = config$params$CT06$meses.a.agregar,
                                               min.n.datos = config$params$CT06$min.n.datos,
                                               registros.historicos = registros.historicos)
  expect_true(all(resultados.CT06$pasa_test.CT06), info = "Prueba datos reales")
  
  con.errores     <- registros.pendientes %>%
    dplyr::filter(fecha >= '2018-08-18' & fecha <= '2018-08-22')  %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor, 5)) %>%
    dplyr::filter(variable_id %in% names(config$params$CT06$parametros)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      fecha == '2018-08-20' & variable_id == "tmax" ~ valor + 100,
      fecha == '2018-08-20' & variable_id == "tmin" ~ valor + 100,
      fecha == '2018-08-20' & variable_id == "tmed" ~ valor + 90,
      fecha == '2018-08-20' & variable_id == "td" ~ valor + 110,
      fecha == '2018-08-20' & variable_id == "pres_est" ~ valor + 140,
      fecha == '2018-08-20' & variable_id == "pres_nm" ~ valor + 140,
      fecha == '2018-08-20' & variable_id == "hr" ~ valor + 360,
      fecha == '2018-08-20' & variable_id == "vmax_f" ~ valor + 100,
      fecha == '2018-08-20' & variable_id == "vmed" ~ valor + 100,
      TRUE ~ valor
    ) )
  resultados.CT06 <- TestContinuidadTemporal06(estacion = estacion,
                                               registros.pendientes = con.errores,
                                               parametros = config$params$CT06$parametros,
                                               metodos.calculo = config$params$CT06$metodos.calculo,
                                               meses.a.agregar = config$params$CT06$meses.a.agregar,
                                               min.n.datos = config$params$CT06$min.n.datos,
                                               registros.historicos = registros.historicos)
  resultados.CT06 <- resultados.CT06 %>% dplyr::filter(fecha == '2018-08-20')
  expect_false(any(resultados.CT06$pasa_test.CT06), info = "Prueba de datos con picos positivos")
  
  con.errores     <- registros.pendientes %>%
    dplyr::filter(fecha >= '2018-08-18' & fecha <= '2018-08-22')  %>%
    dplyr::mutate(valor = rep(dplyr::filter(registros.historicos, fecha == '2018-08-17')$valor, 5)) %>%
    dplyr::filter(variable_id %in% names(config$params$CT06$parametros)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      fecha == '2018-08-20' & variable_id == "tmax" ~ valor - 100,
      fecha == '2018-08-20' & variable_id == "tmin" ~ valor - 100,
      fecha == '2018-08-20' & variable_id == "tmed" ~ valor - 90,
      fecha == '2018-08-20' & variable_id == "td" ~ valor - 110,
      fecha == '2018-08-20' & variable_id == "pres_est" ~ valor - 140,
      fecha == '2018-08-20' & variable_id == "pres_nm" ~ valor - 140,
      fecha == '2018-08-20' & variable_id == "hr" ~ valor - 360,
      fecha == '2018-08-20' & variable_id == "vmax_f" ~ valor - 100,
      fecha == '2018-08-20' & variable_id == "vmed" ~ valor - 100,
      TRUE ~ valor
    ) )
  resultados.CT06 <- TestContinuidadTemporal06(estacion = estacion,
                                               registros.pendientes = con.errores,
                                               parametros = config$params$CT06$parametros,
                                               metodos.calculo = config$params$CT06$metodos.calculo,
                                               meses.a.agregar = config$params$CT06$meses.a.agregar,
                                               min.n.datos = config$params$CT06$min.n.datos,
                                               registros.historicos = registros.historicos)
  resultados.CT06 <- resultados.CT06 %>% dplyr::filter(fecha == '2018-08-20')
  expect_false(any(resultados.CT06$pasa_test.CT06), info = "Prueba de datos con picos negativos")
  
})

