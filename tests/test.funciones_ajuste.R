
context("Funciones ajuste")
# testthat::test_dir('tests')
# testthat::test_file('tests/test.funciones_ajuste.R')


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
  # --- PASO 2. Cargar helpers y paquetes/librerias ----
  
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
  
  # ----------------------------------------------------------------------------
  
  # -----------------------------------------------------------------------------#
  # --- PASO 5. Cargar datos ----
  
  # 1. Cargar datos de prueba 
  datos.a.cargar <- c("estacion.RData", "registros.historicos.RData") 
  load_files(files = datos.a.cargar, env = parent.frame())
  
  # ------------------------------------------------------------------------------
  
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


test_that("Test AjustarMaximaVerosimilitudGamma sin remuestreo", {
  
  skip(paste("Funciones ajuste no se corre porque",
             "fitdistrplus::fitdist y fitdistrplus::bootdist",
             "lanzan una cantidad excesiva de warnings."))
  
  umbral.dia.lluvioso = 0.1
  min.prop.valores.positivos = 0.1
  
  datos.hist <- registros.historicos %>% 
    dplyr::filter(variable_id == "prcp") %>% 
    # no voy a seleccionar los valores mayores al umbral.dia.lluvioso
    # sino que voy a modificar los datos, los menores al umbral.dia.lluvioso van a ser 0
    dplyr::mutate(valor = replace(valor, valor <= umbral.dia.lluvioso, 0)) %>%
    dplyr::mutate(mes_num = lubridate::month(fecha))
  
  prcp.hist.mes <- datos.hist %>% dplyr::filter(mes_num == 10)
  param.gamma.mes <- AjustarMaximaVerosimilitudGamma(dplyr::pull(prcp.hist.mes, valor), 
                                                     numero.muestras = NULL,
                                                     min.tasa.valores.positivos = min.prop.valores.positivos)
  
})


test_that("Test AjustarMaximaVerosimilitudGamma con remuestreo", {
  
  skip(paste("Funciones ajuste no se corre porque",
             "fitdistrplus::fitdist y fitdistrplus::bootdist",
             "lanzan una cantidad excesiva de warnings."))
  
  umbral.dia.lluvioso = 0.1
  min.prop.valores.positivos = 0.1
  
  datos.hist <- registros.historicos %>% 
    dplyr::filter(variable_id == "prcp") %>% 
    dplyr::mutate(valor = replace(valor, valor <= umbral.dia.lluvioso, 0)) %>%
    dplyr::mutate(mes_num = lubridate::month(fecha))
  
  prcp.hist.mes <- datos.hist %>% dplyr::filter(mes_num == 10)
  param.gamma.mes <- AjustarMaximaVerosimilitudGamma(dplyr::pull(prcp.hist.mes, valor), 
                                                     numero.muestras = 100,
                                                     min.tasa.valores.positivos = min.prop.valores.positivos)
  
})


test_that("Test fitdistrplus::fitdist y fitdistrplus::bootdist (datos.hist)", {
  
  skip(paste("Funciones ajuste no se corre porque",
             "fitdistrplus::fitdist y fitdistrplus::bootdist",
             "lanzan una cantidad excesiva de warnings."))
  
  umbral.dia.lluvioso <- 0.1
  min.prop.valores.positivos <- 0.1
  
  datos.hist <- registros.historicos %>% 
    dplyr::filter(variable_id == "prcp") %>% 
    dplyr::mutate(valor = replace(valor, valor <= umbral.dia.lluvioso, 0)) %>%
    dplyr::mutate(mes_num = lubridate::month(fecha))
  
  prcp.hist.mes <- datos.hist %>% dplyr::filter(mes_num == 10)
  
  x <- dplyr::pull(prcp.hist.mes, valor)
  x <- x[which(x > 0)]
  
  # Estimar L-momentos para usar como valores iniciales
  lmomco.fit     <- lmomco::pwm2lmom(lmomco::pwm.ub(x))
  gam.pars.guess <- lmomco::pargam(lmomco.fit, checklmom = TRUE)
  start.params   <- list(shape = unname(gam.pars.guess$para['alpha']), 
                         scale = unname(gam.pars.guess$para['beta']))
  
  # Realizar estimacion por metodo ML
  gam.mle.fit       <- fitdistrplus::fitdist(data = x,
                                             distr = 'gamma',
                                             method = 'mle',
                                             keepdata = FALSE,
                                             start = start.params)
  
  # Realizar bootstrap parametrico para los parametros estimados
  numero.muestras <- 200
  bootstrap <- fitdistrplus::bootdist(f = gam.mle.fit,
                                      bootmethod = "param",
                                      niter = numero.muestras,
                                      silent = TRUE)
  
})


test_that("Test fitdistrplus::fitdist y fitdistrplus::bootdist", {
  
  skip(paste("Funciones ajuste no se corre porque",
             "fitdistrplus::fitdist y fitdistrplus::bootdist",
             "lanzan una cantidad excesiva de warnings."))
  
  # Caso de prueba definido por GP, 
  # ver: def AjustarParametrosGamma ()
  # (/devel/crcssa/script/R/funciones/funciones_comunes.R)
  x <- sort(round(rgamma(150, shape = 2.4, scale = 55.0), 1))
  x <- x[which(x > 0)]
  
  # Estimar L-momentos para usar como valores iniciales
  lmomco.fit     <- lmomco::pwm2lmom(lmomco::pwm.ub(x))
  gam.pars.guess <- lmomco::pargam(lmomco.fit, checklmom = TRUE)
  start.params   <- list(shape = unname(gam.pars.guess$para['alpha']), 
                         scale = unname(gam.pars.guess$para['beta']))
  
  # Realizar estimacion por metodo ML
  gam.mle.fit       <- fitdistrplus::fitdist(data = x,
                                             distr = 'gamma',
                                             method = 'mle',
                                             keepdata = FALSE,
                                             start = start.params)
  
  # Realizar bootstrap parametrico para los parametros estimados
  numero.muestras <- 200
  bootstrap <- fitdistrplus::bootdist(f = gam.mle.fit,
                                      bootmethod = "param",
                                      niter = numero.muestras,
                                      silent = TRUE)
  
})
  


