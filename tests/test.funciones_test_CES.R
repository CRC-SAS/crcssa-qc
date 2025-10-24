
context("Tests unitarios para los tests de Consistencia Espacial")
# testthat::test_dir('tests')
# testthat::test_file('tests/test.funciones_test_CES.R')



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
  load_packages(c("magrittr", "lubridate", "testthat"))
  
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
  source(paste0(config$dir$base, "lib/", "funciones_prediccion.R"), echo = FALSE)
  source(paste0(config$dir$base, "lib/", "funciones_tests_CES.R"), echo = FALSE)
  
  # ----------------------------------------------------------------------------
  
  # ---------------------------------------------------------------------------#
  # --- PASO 5. Cargar datos ----
  
  # 1. Cargar datos de prueba
  datos.a.cargar <- c(
    paste0(config$dir$base, "tests/", "estacion.RData"), 
    paste0(config$dir$base, "tests/", "registros.historicos.RData"), 
    paste0(config$dir$base, "tests/", "registros.pendientes.RData"), 
    paste0(config$dir$base, "tests/", "registros.desechados.RData"), 
    paste0(config$dir$base, "tests/", "estaciones.vecinas.RData"), 
    paste0(config$dir$base, "tests/", "registros.est.vecinas.RData"), 
    paste0(config$dir$base, "tests/", "estaciones.vecinas.test.CES05.RData"), 
    paste0(config$dir$base, "tests/", "registros.est.vecinas.test.CES05.RData"),
    paste0(config$dir$base, "tests/", "estadisticas.precalculadas.test.CES05.RData")) 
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



test_that("Test TestConsistenciaEspacial01", {
  
  # Utilizar solo variables con datos
  variables.con.datos.de.prueba <- intersect(
    registros.est.vecinas %>% dplyr::pull(variable_id) %>% unique(), 
    config$params$CES01$variables
  )
  
  # Test con todos los datos disponibles
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.CES01 <- TestConsistenciaEspacial01(estacion = estacion, 
                                                 registros.pendientes = sin.errores, 
                                                 registros.estacion = registros.completos,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = registros.est.vecinas,
                                                 n.vecinos = config$params$CES01$n.vecinos.a.usar,
                                                 variables.consideradas = variables.con.datos.de.prueba,
                                                 params.reg.espacial = config$params$CES01$params.reg.espacial)
  expect_true(all(resultados.CES01$pasa_test.CES01), info = "Prueba datos reales (datos completos)")
  
  # Test con datos reducidos (la mínima cantidad posible)
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  fecha.busqueda.min <- min(sin.errores$fecha) - lubridate::days(config$params$CES01$params.reg.espacial$ancho.ventana %/% 2)
  fecha.busqueda.max <- max(sin.errores$fecha) + lubridate::days(config$params$CES01$params.reg.espacial$ancho.ventana %/% 2)
  regs.est.reducido <- registros.completos %>% dplyr::filter(fecha >= fecha.busqueda.min & fecha <= fecha.busqueda.max)
  regs.vec.reducido <- registros.est.vecinas %>% dplyr::filter(fecha >= fecha.busqueda.min & fecha <= fecha.busqueda.max)
  resultados.CES01 <- TestConsistenciaEspacial01(estacion = estacion, 
                                                 registros.pendientes = sin.errores, 
                                                 registros.estacion = regs.est.reducido,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = regs.vec.reducido,
                                                 n.vecinos = config$params$CES01$n.vecinos.a.usar,
                                                 variables.consideradas = variables.con.datos.de.prueba,
                                                 params.reg.espacial = config$params$CES01$params.reg.espacial)
  expect_true(all(resultados.CES01$pasa_test.CES01), info = "Prueba datos reales (datos reducidos)")
  
  # Test con todos los datos disponibles
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 10,
      variable_id == "tmin" ~ 20
    ) )
  resultados.CES01 <- TestConsistenciaEspacial01(estacion = estacion, 
                                                 registros.pendientes = con.errores, 
                                                 registros.estacion = registros.completos,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = registros.est.vecinas,
                                                 n.vecinos = config$params$CES01$n.vecinos.a.usar,
                                                 variables.consideradas = variables.con.datos.de.prueba,
                                                 params.reg.espacial = config$params$CES01$params.reg.espacial)
  expect_false(any(resultados.CES01$pasa_test.CES01), info = "Prueba datos erroneos (datos completos)")
  
  # Test con datos reducidos (la mínima cantidad posible)
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 10,
      variable_id == "tmin" ~ 20
    ) )
  fecha.busqueda.min <- min(con.errores$fecha) - lubridate::days(config$params$CES01$params.reg.espacial$ancho.ventana %/% 2)
  fecha.busqueda.max <- max(con.errores$fecha) + lubridate::days(config$params$CES01$params.reg.espacial$ancho.ventana %/% 2)
  regs.est.reducido <- registros.completos %>% dplyr::filter(fecha >= fecha.busqueda.min & fecha <= fecha.busqueda.max)
  regs.vec.reducido <- registros.est.vecinas %>% dplyr::filter(fecha >= fecha.busqueda.min & fecha <= fecha.busqueda.max)
  resultados.CES01 <- TestConsistenciaEspacial01(estacion = estacion, 
                                                 registros.pendientes = con.errores, 
                                                 registros.estacion = regs.est.reducido,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = regs.vec.reducido,
                                                 n.vecinos = config$params$CES01$n.vecinos.a.usar,
                                                 variables.consideradas = config$params$CES01$variables,
                                                 params.reg.espacial = config$params$CES01$params.reg.espacial)
  expect_false(any(resultados.CES01$pasa_test.CES01), info = "Prueba datos erroneos (datos reducidos)")
  
})


test_that("Test TestConsistenciaEspacial02", {
  
  # Utilizar solo variables con datos
  variables.con.datos.de.prueba <- intersect(
    registros.est.vecinas %>% dplyr::pull(variable_id) %>% unique(), 
    config$params$CES02$variables
  )

  # Test con todos los datos disponibles
  # la fecha debe ser el primer dia pendiente o debe iniciar el primer dia pendiente
  # no puede haber huecos entre los datos históricos y los pendientes!!
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-08-18')
  resultados.CES02 <- TestConsistenciaEspacial02(estacion = estacion,
                                                 registros.pendientes = sin.errores,
                                                 registros.estacion = registros.completos,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = registros.est.vecinas,
                                                 n.vecinos = config$params$CES02$n.vecinos.a.usar,
                                                 variables.consideradas = variables.con.datos.de.prueba,
                                                 params.reg.espacial = config$params$CES02$params.reg.espacial)
  expect_true(all(resultados.CES02$pasa_test.CES02), info = "Prueba datos reales (datos completos)")
  
  # Test con datos reducidos (la mínima cantidad posible)
  # la fecha debe ser el primer dia pendiente o debe iniciar el primer dia pendiente
  # no puede haber huecos entre los datos históricos y los pendientes!!
  sin.errores       <- dplyr::filter(registros.pendientes, fecha == '2018-08-18')
  fecha.busqueda.min <- lubridate::floor_date(min(sin.errores$fecha),   unit="month") %m-% base::months(1)
  fecha.busqueda.max <- lubridate::ceiling_date(max(sin.errores$fecha), unit="month") %m+% base::months(1) - lubridate::days(1)
  regs.est.reducido <- registros.completos %>%   dplyr::filter(fecha >= fecha.busqueda.min & fecha <= fecha.busqueda.max)
  regs.vec.reducido <- registros.est.vecinas %>% dplyr::filter(fecha >= fecha.busqueda.min & fecha <= fecha.busqueda.max)
  resultados.CES02 <- TestConsistenciaEspacial02(estacion = estacion,
                                                 registros.pendientes = sin.errores,
                                                 registros.estacion = regs.est.reducido,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = regs.vec.reducido,
                                                 n.vecinos = config$params$CES02$n.vecinos.a.usar,
                                                 variables.consideradas = variables.con.datos.de.prueba,
                                                 params.reg.espacial = config$params$CES02$params.reg.espacial)
  expect_true(all(resultados.CES02$pasa_test.CES02), info = "Prueba datos reales (datos reducidos)")

  # Test con todos los datos disponibles
  # la fecha debe ser el primer dia pendiente o debe iniciar el primer dia pendiente
  # no puede haber huecos entre los datos históricos y los pendientes!!
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-08-18') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 10,
      variable_id == "tmin" ~ 20
    ) )
  resultados.CES02 <- TestConsistenciaEspacial02(estacion = estacion,
                                                 registros.pendientes = con.errores,
                                                 registros.estacion = registros.completos,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = registros.est.vecinas,
                                                 n.vecinos = config$params$CES02$n.vecinos.a.usar,
                                                 variables.consideradas = config$params$CES02$variables,
                                                 params.reg.espacial = config$params$CES02$params.reg.espacial)
  expect_false(any(resultados.CES02$pasa_test.CES02), info = "Prueba datos erroneos (datos completos)")
  
  # Test con datos reducidos (la mínima cantidad posible)
  # la fecha debe ser el primer dia pendiente o debe iniciar el primer dia pendiente
  # no puede haber huecos entre los datos históricos y los pendientes!!
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-08-18') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 10,
      variable_id == "tmin" ~ 20
    ) )
  fecha.busqueda.min <- lubridate::floor_date(min(con.errores$fecha),   unit="month") %m-% base::months(1)
  fecha.busqueda.max <- lubridate::ceiling_date(max(con.errores$fecha), unit="month") %m+% base::months(1) - lubridate::days(1)
  regs.est.reducido <- registros.completos %>%   dplyr::filter(fecha >= fecha.busqueda.min & fecha <= fecha.busqueda.max)
  regs.vec.reducido <- registros.est.vecinas %>% dplyr::filter(fecha >= fecha.busqueda.min & fecha <= fecha.busqueda.max)
  resultados.CES02 <- TestConsistenciaEspacial02(estacion = estacion,
                                                 registros.pendientes = con.errores,
                                                 registros.estacion = regs.est.reducido,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = regs.vec.reducido,
                                                 n.vecinos = config$params$CES02$n.vecinos.a.usar,
                                                 variables.consideradas = config$params$CES02$variables,
                                                 params.reg.espacial = config$params$CES02$params.reg.espacial)
  expect_false(any(resultados.CES02$pasa_test.CES02), info = "Prueba datos erroneos (datos reducidos)")

})

test_that("Test TestConsistenciaEspacial03", { 
  
  # Utilizar solo variables con datos
  variables.con.datos.de.prueba <- intersect(
    registros.est.vecinas %>% dplyr::pull(variable_id) %>% unique(), 
    config$params$CES03$variables
  )
  
  # Test con todos los datos disponibles
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03')
  resultados.CES03 <- TestConsistenciaEspacial03(estacion = estacion, 
                                                 registros.pendientes = sin.errores, 
                                                 registros.estacion = registros.completos,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = registros.est.vecinas,
                                                 n.vecinos = config$params$CES03$n.vecinos.a.usar,
                                                 variables.consideradas = variables.con.datos.de.prueba,
                                                 params.test = config$params$CES03$params.test)
  expect_true(all(resultados.CES03$pasa_test.CES03), info = "Prueba datos reales")
  
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-03') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmin")) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 10,
      variable_id == "tmin" ~ 20
    ) )
  resultados.CES03 <- TestConsistenciaEspacial03(estacion = estacion, 
                                                 registros.pendientes = con.errores, 
                                                 registros.estacion = registros.completos,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = registros.est.vecinas,
                                                 n.vecinos = config$params$CES03$n.vecinos.a.usar,
                                                 variables.consideradas = config$params$CES03$variables,
                                                 params.test = config$params$CES03$params.test)
  expect_false(any(resultados.CES03$pasa_test.CES03), info = "Prueba datos erroneos")
  
})

test_that("Test TestConsistenciaEspacial04", { 
  
  # El día seleccionado debe ser un día con prcp mayor al umbral!
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-17')
  resultados.CES04 <- TestConsistenciaEspacial04(estacion = estacion, 
                                                 registros.pendientes = sin.errores, 
                                                 registros.estacion = registros.completos,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = registros.est.vecinas,
                                                 n.vecinos = config$params$CES04$n.vecinos.a.usar,
                                                 umbral.dia.lluvioso = config$params$CES04$umbral.dia.lluvioso,
                                                 params.test = config$params$CES04$params.test)
  expect_true(all(resultados.CES04$pasa_test.CES04), info = "Prueba datos reales")
  
  # El día seleccionado debe ser un día con prcp mayor al umbral!
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-17') %>%
    dplyr::filter(variable_id == "prcp") %>%
    dplyr::mutate(valor = 100)
  resultados.CES04 <- TestConsistenciaEspacial04(estacion = estacion, 
                                                 registros.pendientes = con.errores, 
                                                 registros.estacion = registros.completos,
                                                 estaciones.vecinas = estaciones.vecinas,
                                                 registros.est.vecinas = registros.est.vecinas,
                                                 n.vecinos = config$params$CES04$n.vecinos.a.usar,
                                                 umbral.dia.lluvioso = config$params$CES04$umbral.dia.lluvioso,
                                                 params.test = config$params$CES04$params.test)
  expect_false(any(resultados.CES04$pasa_test.CES04), info = "Prueba datos erroneos")
  
})

test_that("Test TestConsistenciaEspacial05", { 
  
  # El día seleccionado debe ser un día con prcp mayor al umbral!
  sin.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-7')
  resultados.CES05 <- TestConsistenciaEspacial05(estacion = estacion,
                                                 registros.pendientes = sin.errores,
                                                 estaciones.vecinas = estaciones.vecinas.test.CES05,
                                                 registros.est.vecinas = registros.est.vecinas.test.CES05,
                                                 variables.consideradas = config$params$CES05$variables,
                                                 min.estaciones.prediccion = config$params$CES05$min.estaciones.prediccion,
                                                 sist.ref.coordenadas = config$params$CES05$sist.ref.coordenadas,
                                                 factor.mad = config$params$CES05$factor.mad,
                                                 estadisticas = estadisticas.precalculadas.test.CES05)
  expect_true(all(resultados.CES05$pasa_test.CES05), info = "Prueba datos reales")
  
  # El día seleccionado debe ser un día con prcp mayor al umbral!
  con.errores      <- dplyr::filter(registros.pendientes, fecha == '2018-10-7') %>%
    dplyr::filter(variable_id %in% c("tmax", "tmin", 'tmed', 'td', 'pres_nm', 'hr', 'vmax_f', 'vmed')) %>%
    dplyr::mutate(valor = dplyr::case_when(
      variable_id == "tmax" ~ 10,
      variable_id == "tmin" ~ 20,
      variable_id == "tmed" ~ 10,
      variable_id == "td" ~ 20,
      variable_id == "pres_nm" ~ 900,
      variable_id == "hr" ~ 101,
      variable_id == "vmax_f" ~ 63,
      variable_id == "vmed" ~ 27
    ) )
  resultados.CES05 <- TestConsistenciaEspacial05(estacion = estacion,
                                                 registros.pendientes = con.errores,
                                                 estaciones.vecinas = estaciones.vecinas.test.CES05,
                                                 registros.est.vecinas = registros.est.vecinas.test.CES05,
                                                 variables.consideradas = config$params$CES05$variables,
                                                 min.estaciones.prediccion = config$params$CES05$min.estaciones.prediccion,
                                                 sist.ref.coordenadas = config$params$CES05$sist.ref.coordenadas,
                                                 factor.mad = config$params$CES05$factor.mad,
                                                 estadisticas = estadisticas.precalculadas.test.CES05)
  expect_false(any(resultados.CES05$pasa_test.CES05), info = "Prueba datos erroneos")
  
})
