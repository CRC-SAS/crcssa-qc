
context("Tests unitarios para los tests de Consistencia Entre Variables")
# testthat::test_dir('tests')
# testthat::test_file('tests/test.funciones_test_CEV.R')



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
  source(paste0(config$dir$lib, "FuncionesGenerales.R"), echo = FALSE)
  
  # b) Carga de codigo para controles de calidad
  source(paste0(config$dir$base, "lib/", "funciones_control_calidad.R"), echo = FALSE)
  source(paste0(config$dir$base, "lib/", "funciones_tests_CEV.R"), echo = FALSE)
  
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



test_that("Test TestConsistenciaEntreVariables01", {
  
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.CEV01 <- TestConsistenciaEntreVariables01(registros.pendientes = sin.errores)
  expect_true(all(resultados.CEV01$pasa_test.CEV01), info = "Prueba datos reales")
  
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmed", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 10,
      variable_id == "tmed" ~ 15,
      variable_id == "tmin" ~ 20
    ) )
  resultados.CEV01 <- TestConsistenciaEntreVariables01(registros.pendientes = con.errores)
  expect_false(any(resultados.CEV01$pasa_test.CEV01), info = "Prueba datos erroneos")
  
})


test_that("Test TestConsistenciaEntreVariables02", {
  
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.CEV02 <- TestConsistenciaEntreVariables02(registros.pendientes = sin.errores,
                                                       percentil.tolerancia = config$params$CEV02$perc.tol.tmed2,
                                                       registros.historicos = registros.historicos)
  expect_true(all(resultados.CEV02$pasa_test.CEV02), info = "Prueba datos reales")
  
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmed", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 30,
      variable_id == "tmed" ~ 11, # la tolerancia es 4.2 para arriba y para abajo
      variable_id == "tmin" ~ 0
    ) )
  resultados.CEV02 <- TestConsistenciaEntreVariables02(registros.pendientes = sin.errores,
                                                       percentil.tolerancia = config$params$CEV02$perc.tol.tmed2,
                                                       registros.historicos = registros.historicos)
  expect_true(all(resultados.CEV02$pasa_test.CEV02), info = "Prueba limite inferior (sin error)")
  
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmed", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 30,
      variable_id == "tmed" ~ 19, # la tolerancia es 4.2 para arriba y para abajo
      variable_id == "tmin" ~ 0
    ) )
  resultados.CEV02 <- TestConsistenciaEntreVariables02(registros.pendientes = sin.errores,
                                                       percentil.tolerancia = config$params$CEV02$perc.tol.tmed2,
                                                       registros.historicos = registros.historicos)
  expect_true(all(resultados.CEV02$pasa_test.CEV02), info = "Prueba limite superior (sin error)")
  
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmed", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 30,
      variable_id == "tmed" ~ 10, # la tolerancia es 4.2 para arriba y para abajo
      variable_id == "tmin" ~ 0
    ) )
  resultados.CEV02 <- TestConsistenciaEntreVariables02(registros.pendientes = con.errores,
                                                       percentil.tolerancia = config$params$CEV02$perc.tol.tmed2,
                                                       registros.historicos = registros.historicos)
  expect_false(any(resultados.CEV02$pasa_test.CEV02), info = "Prueba limite inferior (con error)")
  
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmed", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 30,
      variable_id == "tmed" ~ 20, # la tolerancia es 4.2 para arriba y para abajo
      variable_id == "tmin" ~ 0
    ) )
  resultados.CEV02 <- TestConsistenciaEntreVariables02(registros.pendientes = con.errores,
                                                       percentil.tolerancia = config$params$CEV02$perc.tol.tmed2,
                                                       registros.historicos = registros.historicos)
  expect_false(any(resultados.CEV02$pasa_test.CEV02), info = "Prueba limite superior (con error)")
  
})


test_that("Test TestConsistenciaEntreVariables03", {
  
  sin.errores      <- dplyr::filter(
    registros.pendientes, fecha >= '2018-08-18' & fecha <= '2018-08-22')
  resultados.CEV03 <- TestConsistenciaEntreVariables03(
    registros.pendientes = sin.errores)
  # Seleccionar registros a verificar. No se puede aplicar el test ni al primer 
  # registro ni al último. Además, el test solo aplica a la variable tmax.
  resultados.CEV03 <- resultados.CEV03 %>% dplyr::filter(
    fecha >= '2018-08-19' & fecha <= '2018-08-21' & variable_id == "tmax")
  expect_true(all(resultados.CEV03$pasa_test.CEV03), info = "Prueba datos reales")
  
  con.errores      <- dplyr::filter(
    registros.pendientes, fecha >= '2018-08-18' & fecha <= '2018-08-20' & 
      variable_id %in% c("tmax", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      fecha == '2018-08-19' & variable_id == "tmax" ~ 10,
      fecha == '2018-08-18' & variable_id == "tmin" ~ 17,
      fecha == '2018-08-20' & variable_id == "tmin" ~ 20,
      TRUE ~ valor
    ) )
  resultados.CEV03 <- TestConsistenciaEntreVariables03(
    registros.pendientes = con.errores)
  # Seleccionar registros a verificar. No se puede aplicar el test ni al primer 
  # registro ni al último. Además, el test solo aplica a la variable tmax.
  resultados.CEV03 <- resultados.CEV03 %>% dplyr::filter(
    fecha == '2018-08-19' & variable_id == "tmax")
  expect_false(any(resultados.CEV03$pasa_test.CEV03), info = "Prueba datos erroneos")
  
})


test_that("Test TestConsistenciaEntreVariables04", {
  
  sin.errores      <- dplyr::filter(
    registros.pendientes, fecha >= '2018-08-18' & fecha <= '2018-08-22')
  resultados.CEV04 <- TestConsistenciaEntreVariables04(
    registros.pendientes = sin.errores)
  # Seleccionar registros a verificar. No se puede aplicar el test ni al primer 
  # registro ni al último. Además, el test solo aplica a la variable tmin.
  resultados.CEV04 <- resultados.CEV04 %>% dplyr::filter(
    fecha >= '2018-08-19' & fecha <= '2018-08-21' & variable_id == "tmin")
  expect_true(all(resultados.CEV04$pasa_test.CEV04), info = "Prueba datos reales")
  
  con.errores      <- dplyr::filter(
    registros.pendientes, fecha >= '2018-08-18' & fecha <= '2018-08-20' & 
      variable_id %in% c("tmax", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      fecha == '2018-08-19' & variable_id == "tmin" ~ 25,
      fecha == '2018-08-18' & variable_id == "tmax" ~ 17,
      fecha == '2018-08-20' & variable_id == "tmax" ~ 20,
      TRUE ~ valor
    ) )
  resultados.CEV04 <- TestConsistenciaEntreVariables04(
    registros.pendientes = con.errores)
  # Seleccionar registros a verificar. No se puede aplicar el test ni al primer 
  # registro ni al último. Además, el test solo aplica a la variable tmax.
  resultados.CEV04 <- resultados.CEV04 %>% dplyr::filter(
    fecha == '2018-08-19' & variable_id == "tmin")
  expect_false(any(resultados.CEV04$pasa_test.CEV04), info = "Prueba datos erroneos")
  
})


test_that("Test TestConsistenciaEntreVariables05", {
  
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.CEV05 <- TestConsistenciaEntreVariables05(registros.pendientes = sin.errores)
  expect_true(all(resultados.CEV05$pasa_test.CEV05), info = "Prueba datos reales")
  
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("td", "tmed")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "td" ~ 21,
      variable_id == "tmed" ~ 20
    ) )
  resultados.CEV05 <- TestConsistenciaEntreVariables05(registros.pendientes = con.errores)
  expect_false(any(resultados.CEV05$pasa_test.CEV05), info = "Prueba datos erroneos")
  
})


test_that("Test TestConsistenciaEntreVariables06", {
  
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.CEV06 <- TestConsistenciaEntreVariables06(registros.pendientes = sin.errores)
  expect_true(all(resultados.CEV06$pasa_test.CEV06), info = "Prueba datos reales")
  
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("pres_est", "pres_nm")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "pres_est" ~ 1018,
      variable_id == "pres_nm" ~ 1017
    ) )
  resultados.CEV06 <- TestConsistenciaEntreVariables06(registros.pendientes = con.errores)
  expect_false(any(resultados.CEV06$pasa_test.CEV06), info = "Prueba datos erroneos")
  
})


test_that("Test TestConsistenciaEntreVariables07", {
  
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.CEV07 <- TestConsistenciaEntreVariables07(registros.pendientes = sin.errores)
  expect_true(all(resultados.CEV07$pasa_test.CEV07), info = "Prueba datos reales")
  
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("vmax_f", "vmed")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "vmax_f" ~ 7,
      variable_id == "vmed" ~ 12
    ) )
  resultados.CEV07 <- TestConsistenciaEntreVariables07(registros.pendientes = con.errores)
  expect_false(any(resultados.CEV07$pasa_test.CEV07), info = "Prueba datos erroneos")
  
})


test_that("Test TestConsistenciaEntreVariables08", {
  
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.CEV08 <- TestConsistenciaEntreVariables08(registros.pendientes = sin.errores)
  expect_true(all(resultados.CEV08$pasa_test.CEV08), info = "Prueba datos reales")
  
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("vmax_d", "vmax_f")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "vmax_f" ~ 12,
      variable_id == "vmax_d" ~ 0
    ) )
  resultados.CEV08 <- TestConsistenciaEntreVariables08(registros.pendientes = con.errores)
  expect_false(any(resultados.CEV08$pasa_test.CEV08), info = "Prueba datos erroneos")
  
})


test_that("Test TestConsistenciaEntreVariables09", {
  
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.CEV09 <- TestConsistenciaEntreVariables09(registros.pendientes = sin.errores,
                                                       umbral.dia.lluvioso = config$params$CEV09$umbral.dia.lluvioso)
  expect_true(all(resultados.CEV09$pasa_test.CEV09), info = "Prueba datos reales")
  
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("prcp", "nub")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "prcp" ~ 12,
      variable_id == "nub" ~ 0
    ) )
  resultados.CEV09 <- TestConsistenciaEntreVariables09(registros.pendientes = con.errores,
                                                       umbral.dia.lluvioso = config$params$CEV09$umbral.dia.lluvioso)
  expect_false(any(resultados.CEV09$pasa_test.CEV09), info = "Prueba datos erroneos")
  
})


test_that("Test TestConsistenciaEntreVariables10", {
  
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-04')
  resultados.CEV10 <- TestConsistenciaEntreVariables10(registros.pendientes = sin.errores)
  expect_true(all(resultados.CEV10$pasa_test.CEV10), info = "Prueba datos reales")
  
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("helio", "nub")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "helio" ~ 11,
      variable_id == "nub" ~ 8
    ) )
  resultados.CEV10 <- TestConsistenciaEntreVariables10(registros.pendientes = con.errores)
  expect_false(any(resultados.CEV10$pasa_test.CEV10), info = "Prueba datos erroneos")
  
})


test_that("Test TestConsistenciaEntreVariables11", {
  
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.CEV11 <- TestConsistenciaEntreVariables11(registros.pendientes = sin.errores)
  expect_true(all(resultados.CEV11$pasa_test.CEV11), info = "Prueba datos reales")
  
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 11,
      variable_id == "tmin" ~ 11
    ) )
  resultados.CEV11 <- TestConsistenciaEntreVariables11(registros.pendientes = con.errores)
  expect_false(any(resultados.CEV11$pasa_test.CEV11), info = "Prueba datos erroneos")
  
})

