
context("Tests unitarios para los tests de Rango Fijo")
# testthat::test_dir('tests')
# testthat::test_file('tests/test.funciones_test_RF.R')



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
  
  # a) Carga de codigo para controles de calidad
  source(paste0(config$dir$base, "lib/", "funciones_control_calidad.R"), echo = FALSE)
  source(paste0(config$dir$base, "lib/", "funciones_tests_RF.R"), echo = FALSE)
  
  # ----------------------------------------------------------------------------
  
  # ---------------------------------------------------------------------------#
  # --- PASO 5. Cargar datos ----
  
  # 1. Cargar datos de prueba
  datos.a.cargar <- c(
    paste0(config$dir$base, "tests/", "estacion.RData"), 
    paste0(config$dir$base, "tests/", "registros.pendientes.RData")) 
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



test_that("Test TestRangoFijo01", {
  
  sin.errores     <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.RF01 <- TestRangoFijo01(registros.pendientes = sin.errores,
                                     estacion = estacion,
                                     limites = config$params$RF01$lim.rango)
  expect_true(all(resultados.RF01$pasa_test.RF01), info = "Prueba datos reales")
  
  sin.errores     <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id %in% c("tmax", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 49.0,
      variable_id == "tmin" ~ -39.0
    ) )
  resultados.RF01 <- TestRangoFijo01(registros.pendientes = sin.errores,
                                     estacion = estacion,
                                     limites = config$params$RF01$lim.rango)
  expect_true(all(resultados.RF01$pasa_test.RF01), info = "Max tmax y tmin que pasan el test")
  
  con.errores       <- registros.pendientes %>% 
    dplyr::filter(fecha == '2018-10-03' & variable_id %in% names(config$params$RF01$lim.rango)) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 49.1,
      variable_id == "tmin" ~ -39.1,
      variable_id == "tmed" ~ 49.1,
      variable_id == "td" ~ -39.1,
      variable_id == "pres_est" ~ 10008.4,
      variable_id == "pres_nm" ~ 18.9,
      variable_id == "prcp" ~ 1000,
      variable_id == "hr" ~ 101,
      variable_id == "helio" ~ 20,
      variable_id == "nub" ~ 10,
      variable_id == "vmax_d" ~ 37,
      variable_id == "vmax_f" ~ 63,
      variable_id == "vmed" ~ 27
    ) )
  resultados.RF01   <- TestRangoFijo01(registros.pendientes = con.errores,
                                       estacion = estacion,
                                       limites = config$params$RF01$lim.rango)
  expect_false(any(resultados.RF01$pasa_test.RF01), info = "Valores fuera de rango")
  
})

