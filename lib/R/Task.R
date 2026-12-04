require(R6)
require(iterators)
require(utils)
require(purrr)
require(foreach)
require(DBI)
require(RPostgres)
require(R.utils)
require(pool)
require(snow)
require(doSNOW)


Task <- R6Class("Task",
  private = list(
    parent.script = NULL,
    start.time    = NULL,
    end.time      = NULL,
    func.name     = NULL,
    db.config     = NULL,
    facades       = NULL,
    packages      = NULL,
    timeout.value = NULL,
    errors        = NULL,
    warnings      = NULL,
    log.warnings  = NULL
  ),
  public = list(
    initialize = function(
      parent.script,
      func.name,
      db.config = NULL,
      packages = NULL,
      facades = NULL,
      timeout.value = NULL,
      log.warnings = FALSE
    ) {

      if (is.null(parent.script) || (class(parent.script)[1] != "Script")) {
        stop("Script padre invalido")
      }
      if (is.null(func.name) || (class(func.name)[1] != "character")) {
        stop("Nombre de funcion invalida")
      }
      if (! is.null(facades) && is.null(db.config)) {
        stop(paste0("Para especificar facades, debe ingresar los ",
                    "datos de acceso a la base de datos"))
      }

      private$parent.script <- parent.script
      private$func.name     <- func.name
      private$db.config     <- db.config
      private$packages      <- packages
      private$facades       <- facades
      private$timeout.value <- timeout.value
      private$errors        <- list()
      private$warnings      <- list()
      private$log.warnings  <- log.warnings
    },

    getFuncName = function() {
      return (private$func.name)
    },

    getStartTime = function() {
      return (private$start.time)
    },

    getEndTime = function() {
      return (private$end.time)
    },

    getErrors = function() {
      return (private$errors)
    },
    
    getWarnings = function() {
      return (private$warnings)
    },

    getDBConfig = function() {
      return (private$db.config)
    },

    getPackages = function() {
      return (private$packages)
    },

    getFacades = function() {
      return (private$facades)
    },

    getTimeoutValue = function() {
      return (private$timeout.value)
    },

    run = function(number.of.processes, input.values, ...) {
      
      # Capturar argumentos (...)
      task.params <- list(...)

      # Verificar tipos válidos para input.values
      if (!inherits(input.values, "data.frame")
          && !is.vector(input.values) && !is.list(input.values)) {
        stop("La variable input.values debe ser un data.frame, lista o vector")
      }

      # Calcular número total de datos de entrada
      number.of.input.values <- length(input.values)
      if (inherits(input.values, "data.frame")) {
        number.of.input.values <- nrow(input.values)
      }

      # Extraer funciones del global environment
      functions <- names(purrr::keep(
        .x = base::mget(
          ls(envir = globalenv()), envir = globalenv()),
        .p = base::is.function
      ))

      # Crear cluster
      output.file <- paste0(private$parent.script$getLogDir(), "/",
                            private$parent.script$getName(), "-",
                            private$func.name, ".out")
      cluster  <- snow::makeCluster(type = "SOCK",
                                    spec = rep('localhost',
                                      length.out = number.of.processes),
                                    outfile = output.file)
      doSNOW::registerDoSNOW(cluster)  # reg cluster as backend for %dopar%

      # Configuración del logger (para que no se solapen las salidas al log)
      log.file <- paste0(private$parent.script$getLogDir(), "/", 
                         private$parent.script$getName(), "-",
                         private$func.name, ".log")
      cat("", file = log.file)  # truncar pre-existentes
      loginit <- function(log_file) {
        log.level <- futile.logger::INFO
        if ( Sys.getenv(x = "LOG_LEVEL", unset = "") != "" ) {
          switch(toupper(Sys.getenv(x = "LOG_LEVEL")),
            TRACE = { log.level <- futile.logger::TRACE },
            DEBUG = { log.level <- futile.logger::DEBUG },
            INFO = { log.level <- futile.logger::INFO },
            WARN = { log.level <- futile.logger::WARN },
            WARNING = { log.level <- futile.logger::WARN },
            ERROR = { log.level <- futile.logger::ERROR },
            FATAL = { log.level <- futile.logger::FATAL })
        }
        futile.logger::flog.threshold(threshold = log.level)
        futile.logger::flog.layout(futile.logger::layout.format('[~l] [~t] ~m'))
        futile.logger::flog.appender(futile.logger::appender.file(log_file))
      }
      foreach::foreach(input.value=rep(log.file, number.of.processes),
                       .packages='futile.logger') %dopar% loginit(input.value)

      # Crear un logger exclusivo para informar el avance
      futile.logger::flog.threshold(
        futile.logger::INFO, name = "progress.logger")
      futile.logger::flog.appender(
        futile.logger::appender.console(), name = "progress.logger")
      futile.logger::flog.layout(
        futile.logger::layout.format('[~l] [~t] ~m'), name = "progress.logger")

      # Crear función de progreso textual
      progressBarFunction <- function(n) {
        futile.logger::flog.info(
            msg = sprintf(
              "-- Iteración %d de un total de %d",
                  n, number.of.input.values),
            name = "progress.logger")
      }

      # Tomar tiempo de inicio de la ejecución
      private$start.time <- Sys.time()

      # Ejecutar procesamiento paralelo e informar resultados
      parallel.results <- foreach::foreach(
        i = seq_len(number.of.input.values),
          .packages = private$packages,
          .errorhandling = 'pass',
          .options.snow = list(
            progress = progressBarFunction),
          .export = functions,
          .verbose = FALSE) %dopar% {

        # Agrupar tareas en una función
        workerTask <- function() {

          # Extraer el elemento correspondiente a la iteración
          input.value <- NULL
          if (inherits(input.values, "data.frame")) {
            input.value <- input.values[i, , drop = FALSE]
          } else {
            input.value <- input.values[[i]]
          }

          # Conexión a la BD
          child.conn <- NULL

          # Resultado de ejecutar la tarea con purrr::quietly
          task.result <- list(
            result   = NULL,
            output = NULL,
            messages = NULL,
            warnings = NULL
          )  # ver: https://purrr.tidyverse.org/reference/quietly.html

          tryCatch({

            # Definir si se debe usar un pool de conexiones o no
            a.connection.pool.must.be.used <- FALSE
            if (!is.null(private$db.config$pool) && private$db.config$pool)
              a.connection.pool.must.be.used <- TRUE

            # Crear conexion a base de datos y hacer setConnection en facades
            if (! is.null(private$facades)) {
              Sys.setenv(TZ = "UTC")
              if (a.connection.pool.must.be.used) {
                child.conn <- pool::dbPool(
                  drv = RPostgres::Postgres(),
                  dbname = private$db.config$name,
                  user = private$db.config$user,
                  password = private$db.config$pass,
                  host = private$db.config$host,
                  port = private$db.config$port,
                  # Pool-specific settings:
                  minSize = 1,  # Min number of connections in the pool
                  maxSize = number.of.processes,  # Max number of connections in the pool
                  idleTimeout = 60,  # Closes connections idle after 60 seconds
                  validationInterval = 0  # Validates connections on every checkout
                )
              } else {
                child.conn <- DBI::dbConnect(
                  drv = RPostgres::Postgres(),
                  dbname = private$db.config$name,
                  user = private$db.config$user,
                  password = private$db.config$pass,
                  host = private$db.config$host,
                  port = private$db.config$port
                )
              }
              DBI::dbExecute(child.conn, "SET TIME ZONE 'UTC'")
              # Hacer setConnection en facades
              for (facade.name in names(private$facades)) {
                a.facade <- private$facades[[facade.name]]
                a.facade$setConnection(child.conn)
                task.params[[facade.name]] <- a.facade
              }
            }

            # Agregar parametros default
            task.params$script      <- private$parent.script
            task.params$input.value <- input.value

            # Resolver el nombre de la función a una función real
            # Se indica el paquete porque sino puede terminarse una
            #   función get que pertence a otro paquete! Lo que ya
            #   pasó con https://CRAN.R-project.org/package=config
            task.fn <- base::get(private$func.name)

            # Wrap the function to capture side-effects
            # See: https://purrr.tidyverse.org/reference/quietly.html
            wrapped.fn <- purrr::quietly(task.fn)

            # Ejecutar función
            if (! is.null(private$timeout.value)) {
              # Ejecutar la función con un timeout
              task.result <- R.utils::withTimeout(
                {
                  rlang::exec(wrapped.fn, !!!task.params)
                },
                timeout = private$timeout.value,
                # El timeout debe considerarse un error. Antes
                # se consideraba como un warnings, pero no es
                # el enfoque correcto. El timeout indica que
                # la tarea no se pudo ejecutar de manera exitosa,
                # y el problema debe ser reportado.
                onTimeout = "error")  # El timeout debe ser un error
            } else {
              # Ejecutar la función sin un timeout
              task.result <- rlang::exec(wrapped.fn, !!!task.params)
            }

            # Procesar warnings
            if (private$log.warnings) {
              fn_warnings <- na.omit(task.result$warnings)
              if (length(fn_warnings) > 0) {
                private$parent.script$warn(paste0(
                  "Warning procesando objeto ", toString(input.value[1:2])))
                for (w in fn_warnings) {
                  private$parent.script$warn(paste0(
                    "- MESSAGE: ", toString(w))) }
                private$parent.script$warn(paste0(
                  "- CALL: ", private$func.name, "()"))
              }
            }

            # Retornar el resultado final
            return (list(
              input.value = input.value,
              output.value = task.result$result,
              error = NULL,
              warnings = task.result$warnings))

          }, error = function(err) {

            # Definir mensaje introductorio
            intro <- paste0(
              "Error procesando objeto ", toString(input.value[1:2]))

            # Preprocesar error
            err_msg <- gsub(
              "\r?\n|\r", " ", toString(err$message))

            # Obtener el nivel de log actualmente activo
            current_threshold <- private$parent.script$getLogLevel()

            # Si estamos en modo DEBUG o más detallado (TRACE)
            if (current_threshold >= futile.logger::DEBUG) {

              # Obtner información sobre la llamada
              call_info <- ifelse(
                test = !is.null(err$call),
                yes = paste(deparse(err$call), collapse = " "),
                no = "N/A")

              # Formato detallado para DEBUG:
              #   intro + mensaje + función que falló + call/trace
              err_msg <- paste0(intro,
                " | Detalle técnico: '", err_msg, "'",
                " | Llamada: ", call_info)

              # Agregar traza completa, cuando esté disponible
              if (!is.null(err$trace)) {
                err_trace <- utils::capture.output(print(err$trace))
                err_msg   <- paste0(err_msg,
                  "Stack Trace:\n", paste(err_trace, collapse = '\n'))
              }

              # Reportar el error en el log
              private$parent.script$error(
                mensaje = err_msg, abort.execution = FALSE)

            } else {

              # Formato detallado:
              #   intro + mensaje
              err_msg <- paste0(intro, ": ", err_msg)

              # Reportar el error en el log
              private$parent.script$error(
                mensaje = err_msg, abort.execution = FALSE)

            }

            # Retornar información sobre el error
            return (list(
              input.value = input.value,
              output.value = NULL,
              error = err,
              warnings = NULL)) # En caso de error nunca hay warnings!

          }, finally = {  # Esta sección se ejecuta siempre sí o sí.

            # Desconectar la base de datos.
            if (inherits(child.conn, "Pool")) {
              private$parent.script$info(
                mensaje = "Cerrando pool de conexiones a base de datos")
              pool::poolClose(child.conn)
            }
            if (inherits(child.conn, "DBIConnection")) {
              private$parent.script$info(
                mensaje = "Cerrando conexión a base de datos")
              DBI::dbDisconnect(child.conn)
            }

          })  # fin tryCatch
        }

        # Ejecutar workerTask
        workerTask()

      }  # fin foreach

      # Desconectar el cluster
      foreach::registerDoSEQ()  # unregister cluster as backend for %dopar%
      snow::stopCluster(cluster)  # close/stop cluster

      # Tomar tiempo de fin de la ejecución
      private$end.time <- Sys.time()

      # Separar resultados de errores y warnings
      results <- parallel.results %>% 
        purrr::keep(~ is.null(.x$error)) %>%
        purrr::map(~ .x$output.value)

      private$errors <- parallel.results %>%
        purrr::keep(~ !is.null(.x$error))

      private$warnings <- parallel.results %>%
        purrr::keep(~ !is.null(.x$warnings))

      # Retornar resultados.
      return (results)
    }
  )
)
