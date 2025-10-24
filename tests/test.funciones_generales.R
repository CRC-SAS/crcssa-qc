
context("Funciones generales")
# testthat::test_dir('tests')
# testthat::test_file('tests/test.funciones_generales.R')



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
  
  # ----------------------------------------------------------------------------
  
  # ---------------------------------------------------------------------------#
  # --- PASO 5. Configurar futile.logger ----
  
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




test_that("Test biweight", {
  expect_identical(biweight(c(1,3,5,2,5,8))$bwtmean, 3.92255082226536533340777168632484972476959228515625)
  expect_identical(biweight(c(1,3,5,2,5,8))$bwtstd, 2.5258830256962152560618051211349666118621826171875)
})


test_that("Test CalcularEstadisticasDescriptivas", {
  load_files("tmax.RData")
  
  estadisticas <- CalcularEstadisticasDescriptivas(fechas = dplyr::pull(tmax, fecha), 
                                                   valores = dplyr::pull(tmax, valor), 
                                                   ancho.ventana = 5, min.cantidad.datos = 10,
                                                   agrupar.por = "dia")
  expect_identical(estadisticas[1,]$cantidad_datos, 293)
  expect_identical(estadisticas[1,]$p25, 27.199999999999999289457264239899814128875732421875)
  expect_identical(estadisticas[1,]$mediana, 30.199999999999999289457264239899814128875732421875)
  expect_identical(estadisticas[1,]$p75, 32.2000000000000028421709430404007434844970703125)
  expect_identical(estadisticas[1,]$media, 29.753924914675767610106049687601625919342041015625)
  expect_identical(estadisticas[1,]$media_biweight, 29.87134726674897677867193124257028102874755859375)
  expect_identical(estadisticas[1,]$desviacion_estandar, 3.779309200824771952653691187151707708835601806640625)
  expect_identical(estadisticas[1,]$desviacion_estandar_biweight, 3.83459323309552591041438063257373869419097900390625)
  expect_identical(estadisticas[1,]$desviacion_mediana_absoluta, 3.706499999999999683808482586755417287349700927734375)
  expect_identical(estadisticas[1,]$pseudo_desviacion_estandar, 3.706449221645666369795435457490384578704833984375)
  expect_identical(estadisticas[1,]$rango_intercuartil, 5.000000000000003552713678800500929355621337890625)
  
})



