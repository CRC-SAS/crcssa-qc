# -----------------------------------------------------------------------------#
# --- PASO 1. Inicializar entorno ----
# -----------------------------------------------------------------------------#

# i. Borrar objetos y configurar time zone
rm(list = ls()); gc()
Sys.setenv(TZ = "UTC")

# ii. Cargar paquetes a utilizar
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
# --- PASO 2. Leer archivos YML de configuracion y parametros ----
# -----------------------------------------------------------------------------#

# i. Leer YML de configuracion
args <- base::commandArgs(trailingOnly = TRUE)
if (length(args) > 0) {
  archivo.config <- args[1]
} else {
  # No vino el archivo de configuracion por linea de comandos.
  # Utilizo un archivo default
  archivo.config <- paste0(getwd(),
                           "/configuracion_estadisticas_anomalias_predicciones_espaciales.yml")
}

if (! file.exists(archivo.config)) {
  stop(paste0("El archivo de configuracion de ", archivo.config, " no existe\n"))
} else {
  cat(paste0("Leyendo archivo de configuracion ", archivo.config, "...\n"))
  config <- yaml::yaml.load_file(archivo.config)
}
rm(archivo.config, args)
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- PASO 3. Cargar librerias propias e iniciar script ----
# -----------------------------------------------------------------------------#

# a. Carga de clases de uso general
source(paste0(config$dir$lib, "Facade.R"), echo = FALSE)
source(paste0(config$dir$lib, "Estacion.R"), echo = FALSE)
source(paste0(config$dir$lib, "Estadistico.R"), echo = FALSE)
source(paste0(config$dir$lib, "RegistroDiario.R"), echo = FALSE)
source(paste0(config$dir$lib, "Script.R"), echo = FALSE)
source(paste0(config$dir$lib, "Task.R"), echo = FALSE)

# b. Carga de codigo para controles de calidad
source(paste0(config$dir$base, "lib/", "funciones_prediccion.R"), echo = FALSE)

# c. Chequear que no esten corriendo las dependencias.
#    Si alguna esta corriendo, la ejecucion debe cancelarse.
for (dep in config$script$dependencies) {
  script.dependencia <- Script$new(
    name = dep$name)
  script.dependencia$assertNotRunning()
  rm(script.dependencia)
}

# d. Iniciar script y obtener fecha de ejecucion
script <- Script$new(
  name = config$script$name)
script$start()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- PASO 4. Conectar a base de datos e instanciar facades ----
# -----------------------------------------------------------------------------#

# a. Conectar a base de datos e indicar timezone para la sesion
con <- DBI::dbConnect(
  drv = RPostgres::Postgres(),
  dbname = config$db$name,
  user = config$db$user,
  password = config$db$pass,
  host = config$db$host,
  port = config$db$port)
DBI::dbExecute(con, "SET TIME ZONE 'UTC'")

# b. Crear facades para manipular entidades
estacion.facade    <- EstacionFacade$new(con)
estadistico.facade <- EstadisticoFacade$new(con)

# c. Buscar estaciones
script$info("Buscando estaciones para controlar la calidad de sus datos")
estaciones <- estacion.facade$buscar() %>% 
  dplyr::filter(pais_id != "AQ")

# d. Buscar IDs de estaciones con estadísticas
script$info("Buscando IDs de estaciones con estadísticas")
ids.con.estadisticas <- 
  estadistico.facade$buscarEstadisticasDiferenciasPrediccionEspacial() %>%
  dplyr::distinct(omm_id)
if (nrow(ids.con.estadisticas) > 0) {
  estaciones %<>% dplyr::filter(! omm_id %in% ids.con.estadisticas$omm_id)
}

# e. Cerrar conexion a base de datos
DBI::dbDisconnect(con)

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- PASO 5. Procesar estadisticas de anomalias por estacion ----
# -----------------------------------------------------------------------------#

# Crear tarea distribuida y ejecutarla
task.estadisticas <- Task$new(parent.script = script, 
                              func.name = "ProcesarEstacion",
                              db.config = config$db,
                              facades = list(
                                registro.diario.facade = RegistroDiarioFacade$new(NULL), 
                                estacion.facade = EstacionFacade$new(NULL)),
                              packages = list.of.packages)

# Ejecutar tarea distribuida
script$info("Calculando estadísticas de anomalías de predicción")
resultados.estadisticas <- task.estadisticas$run(number.of.processes = config$max.procesos, 
                                                 input.values = estaciones, config = config)
script$info("Cálculo de estadísticas de anomalías de predicción, FINALIZADO!!")

script$info("Analizando resultados del cálculo de estadísticas de anomalías:")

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
  script$info("No se lanzaron warnings durante el cálculo de estadísticas de anomalías!")
}

# Si hay errores, terminar ejecucion
task.estadisticas.errors <- task.estadisticas$getErrors()
if (length(task.estadisticas.errors) > 0) {
  for (error.obj in task.estadisticas.errors) {
    script$error(sprintf("(omm_id=%s, nombre=%s): %s", 
                         error.obj$input.value$omm_id, 
                         error.obj$input.value$nombre, 
                         error.obj$error),
                 abort.execution = FALSE)
  }
  DBI::dbDisconnect(con)
  script$error("Finalizando script de forma ANORMAL")
} else {
  script$info("No han ocurrido errores durante el cálculo de estadísticas de anomalías!")
}

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- PASO 6. Finalizar script (borrar PID del proceso) ----
# -----------------------------------------------------------------------------#

# Borrar PID
script$stop()

# ------------------------------------------------------------------------------
