
# Ir al directorio de tests
# setwd("/home/dbonhaure/RStudioProjects/ControlCalidadDatosDiarios/tests")

# Volver al directorio original
# setwd("/home/dbonhaure/RStudioProjects/ControlCalidadDatosDiarios")


# Función que permite silenciar soft-deprecated warnings!
scoped_lifecycle_soft_deprecated_warnings_silence <- function(frame = rlang::caller_env()) {
  rlang::local_options(
    lifecycle_disable_verbose_retirement = TRUE, .frame = frame
  )
}

# Función que silencia todos los warnings!
scoped_lifecycle_silence <- function(frame = rlang::caller_env()) {
  rlang::local_options(
    lifecycle_disable_warnings = TRUE, .frame = frame
  )
}
with_lifecycle_silence <- function(expr) {
  scoped_lifecycle_silence()
  expr
}


# Función que permite cargar datos desde archivos 
# Si no se encuentra un archivo, se skip el test
load_files <- function(files, env = parent.frame()) {
  
  for (file.name in files) {
    if (base::file.exists(file.name)) {
      base::load(file = file.name, envir = env)
    } else {
      testthat::skip(glue::glue("No existe el archivo: {file.name}\n"))
    } 
  }
  
}


# Función que lee los archivos de configuración necesarios
load_conf <- function() {
  
  # a. Definir path a los archivos de configuración
  conf.path <- Sys.getenv(x = "QCD_CFP", unset = "unset")
  if (conf.path == "unset") {
    skip_message <- paste0(
      "No se ha definido el path a los archivos de configuración. ",
      "Variable de entorno QCD_CFP.\n")
    testthat::skip(skip_message)
  }
  
  # b. Cargar configuraciones y parametros
  archivo.config <- glue::glue("{conf.path}/configuracion_control_calidad_convencionales.yml")
  if (! file.exists(archivo.config)) {
    testthat::skip(glue::glue("No existe el archivo de configuracion: {archivo.config}\n"))
  } else {
    config <- yaml::yaml.load_file(archivo.config)
  }
  
  archivo.params <- glue::glue("{conf.path}/parametros_control_calidad_convencionales.yml")
  if (! file.exists(archivo.params)) {
    testthat::skip(glue::glue("No existe el archivo de parametros: {archivo.params}\n"))
  } else {
    config$params <- yaml::yaml.load_file(archivo.params)
  }
  
  # c. Se libera espacio
  rm(archivo.config, archivo.params); gc()
  
  # d. Retornar configuracion
  return(config)
  
}


# Función que carga los paquetes/librerias necesarios
load_packages <- function(list.of.packages) {
  
  # a. Si no se indicó paquetes, entonces se cargan los siguientes
  if (base::missing(list.of.packages)) {
    list.of.packages <- c("anomalize", "DBI", "dplyr", "dbplyr",
                          "lubridate", "magrittr", "purrr", "RPostgres", "stringr",
                          "tibble", "tibbletime", "tbl2xts", "utils", "yaml", "zoo",
                          "futile.logger", "rlang", "glue", "testthat")
  }
  
  # b. Cargar paquetes a utilizar
  for (pack in list.of.packages) {
    if (! require(pack, character.only = TRUE)) {
      stop(glue::glue("Paquete no encontrado: {pack}"))
    }
  }
  
  # c. Se libera espacio
  rm(pack,list.of.packages); gc()
  
}
