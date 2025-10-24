# ---
# --- Control de calidad de datos en alta resolucion temporal
# --- de estaciones meteorologicas convencionales
# ---

# -----------------------------------------------------------------------------#
# --- PASO 1. Inicializar entorno ----

# i. Borrar objetos existentes en el ambiente
rm(list = ls()); gc()

# ii. Configurar huso horario en UTC
Sys.setenv(TZ = "UTC")

# iii. Cargar paquetes a utilizar
# Paquetes para poder usar dplyr::`%>%` y magrittr::`%<>%`, deben ser caragdos
# aunque no se usen en este archivo porque sino no se cargan al paralelizar
list.of.ops.pkgs <- c("dplyr", "magrittr")
# Paquetes utilizados en este archivo
list.of.packages <- c("anomalize", "DBI", "dplyr", "dbplyr", "lubridate",
                      "magrittr", "purrr", "RPostgres", "stringr","tibble",
                      "tibbletime", "tbl2xts", "utils", "yaml", "zoo",
                      "futile.logger", "rlang", "glue", "furrr", "insol",
                      "KScorrect", "snow", "doSNOW", "lmomco", "stlplus",
                      "fitdistrplus", "sf", "fields", "gstat", "fs", "R6",
                      "sp", "tidyr")
# Todos los paquetes necesario (sin duplicados)
list.of.packages <- unique(c(list.of.ops.pkgs, list.of.packages))
for (pack in list.of.packages) {
  if (! require(pack, character.only = TRUE)) {
    stop(paste0("Paquete no encontrado: ", pack))
  }
}

rm(pack); gc()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- PASO 2. Leer archivos YML de configuracion y parametros----

# i. Leer YML de configuracion
args <- base::commandArgs(trailingOnly = TRUE)
if (length(args) > 0) {
  archivo.config <- args[1]
} else {
  # No vino el archivo de configuracion por linea de comandos.
  # Utilizo un archivo default
  archivo.config <- paste0(getwd(),
                           "/configuracion_control_calidad_convencionales.yml")
}

if (! file.exists(archivo.config)) {
  stop(paste0("El archivo de configuracion de ", archivo.config, " no existe\n"))
} else {
  cat(paste0("Leyendo archivo de configuracion ", archivo.config, "...\n"))
  config <- yaml::yaml.load_file(archivo.config)
}

# ii. YML de parametros para los controles de calidad
if (length(args) > 1) {
  archivo.params <- args[2]
} else {
  # No vino el archivo de parametros por linea de comandos.
  # Utilizo un archivo default
  archivo.params <- paste0(getwd(), "/parametros_control_calidad_convencionales.yml")
}
if (! file.exists(archivo.params)) {
  stop(paste0("El archivo de parametros de ", archivo.params, " no existe\n"))
} else {
  cat(paste0("Leyendo archivo de parametros ", archivo.params, "...\n"))
  config$params <- yaml::yaml.load_file(archivo.params)
}

rm(archivo.config, archivo.params, args); gc()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- PASO 3. Cargar librerias propias e iniciar script ----

# a. Carga de clases de uso general
source(paste0(config$dir$lib, "Facade.R"), echo = FALSE)
source(paste0(config$dir$lib, "Estacion.R"), echo = FALSE)
source(paste0(config$dir$lib, "Estadistico.R"), echo = FALSE)
source(paste0(config$dir$lib, "RegistroDiario.R"), echo = FALSE)
source(paste0(config$dir$lib, "Script.R"), echo = FALSE)
source(paste0(config$dir$lib, "Task.R"), echo = FALSE)
source(paste0(config$dir$lib, "FuncionesAjuste.R"), echo = FALSE)
source(paste0(config$dir$lib, "FuncionesGenerales.R"), echo = FALSE)

# b. Carga de codigo para controles de calidad
source(paste0(config$dir$base, "lib/", "funciones_control_calidad.R"), echo = FALSE)
source(paste0(config$dir$base, "lib/", "funciones_prediccion.R"), echo = FALSE)
source(paste0(config$dir$base, "lib/", "funciones_tests_RF.R"), echo = FALSE)
source(paste0(config$dir$base, "lib/", "funciones_tests_RV.R"), echo = FALSE)
source(paste0(config$dir$base, "lib/", "funciones_tests_CT.R"), echo = FALSE)
source(paste0(config$dir$base, "lib/", "funciones_tests_CEV.R"), echo = FALSE)
source(paste0(config$dir$base, "lib/", "funciones_tests_CES.R"), echo = FALSE)
source(paste0(config$dir$base, "lib/", "funciones_tests.R"), echo = FALSE)

# c. Chequear que no este corriendo el script de actualizacion.
#    Si esta corriendo, la ejecucion debe cancelarse.
dependencias <- c(
  "ActualizadorDatosEstacionesConvencionales", 
  "ActualizadorDatosEstacionesConvencionalesINMET", 
  "ActualizadorDatosEstacionesConvencionalesINIA")
if (fs::dir_exists(config$dir$actualizacion$run)) {
  for (dep in dependencias) {
    script.actualizacion <- Script$new(
      run.dir = config$dir$actualizacion$run, name = dep)
    script.actualizacion$assertNotRunning()
    rm(script.actualizacion)
  }
} else {
  stop("No se encontró la carpeta ", config$dir$actualizacion$run, ". No se pudo ",
       "determinar si los scripts de actualización están corriendo o no!! Este script ",
       "no puede ejecutarse si los scripts de actualización están corriendo!!.")
}
  
# d. Iniciar script y obtener fecha de ejecucion
script <- Script$new(run.dir = config$dir$run,
                     name = "ControlCalidadDatosDiarios",
                     create.appender = TRUE)
script$assertNotRunning()
script$start()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- PASO 4. Conectar a base de datos e instanciar facades ----

# a. Conectar a la base de datos e indicar que el huso horario a utilizar es UTC
con <- DBI::dbConnect(drv = RPostgres::Postgres(),
                      dbname = config$db$name,
                      user = config$db$user,
                      password = config$db$pass,
                      host = config$db$host,
                      port = config$db$port)
DBI::dbExecute(con, "SET TIME ZONE 'UTC'") # Definir zona horaria como UTC

# b. Crear facades para manipular entidades (estaciones)
estacion.facade <- EstacionFacade$new(con)

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- PASO 5. Efectuar controles de calidad por estacion ----

# Buscar estaciones a las cuales se les aplicara el control de calidad
script$info("Buscando estaciones convencionales para controlar datos")
estaciones <- estacion.facade$buscar() %>% 
  dplyr::filter(pais_id != "AQ", pais_id %in% config$params$paises.a.considerar)

# Crear tarea distribuida y ejecutarla
task.control.calidad <- Task$new(parent.script = script, 
                                 func.name = "ControlCalidadDatosEstacionConvencional",
                                 db.config = config$db,
                                 facades = list(
                                   registro.diario.facade = RegistroDiarioFacade$new(NULL), 
                                   estacion.facade = EstacionFacade$new(NULL),
                                   estadistico.facade = EstadisticoFacade$new(NULL)),
                                 packages = list.of.packages,
                                 log.warnings = FALSE)

# Ejecutar tarea distribuida
script$info("Ejecutando controles de calidad sobre registros pendientes de estaciones convencionales")
resultados.control.calidad <- task.control.calidad$run(number.of.processes = config$max.procesos, 
                                                       input.values = estaciones, config = config)
script$info("Ejecución de controles de calidad sobre registros pendientes, FINALIZADA!!")

script$info("Analizando resultados de la ejecución de los controles de calidad:")

# Si hay warnings, reportarlos
task.control.calidad.warnings <- task.control.calidad$getWarnings()
if (length(task.control.calidad.warnings) > 0) {
  for (warnings.obj in task.control.calidad.warnings) {
    for (warning.obj.message in warnings.obj$warnings) {
      script$warn(sprintf("(omm_id=%s, nombre=%s): %s",
                          warnings.obj$input.value$omm_id,
                          warnings.obj$input.value$nombre,
                          warning.obj.message))
    }
  }
} else {
  script$info("No se lanzaron warnings durante la ejecución de los controles de calidad!")
}

# Si hay errores, terminar ejecucion
task.control.calidad.errors <- task.control.calidad$getErrors()
if (length(task.control.calidad.errors) > 0) {
  for (error.obj in task.control.calidad.errors) {
    script$error(sprintf("(omm_id=%s, nombre=%s): %s", 
                         error.obj$input.value$omm_id, 
                         error.obj$input.value$nombre, 
                         error.obj$error),
                 abort.execution = FALSE)
  }
  DBI::dbDisconnect(con)
  script$error("Finalizando script de forma ANORMAL")
} else {
  script$info("No han ocurrido errores durante la ejecución de los controles de calidad!")
}

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- PASO 6. Finalizar script cerrando conexion a base de datos ----

# a. Cerrar conexion a base de datos
DBI::dbDisconnect(con)

# b. Finalizar script
script$stop()
# ------------------------------------------------------------------------------

