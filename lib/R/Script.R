require(R6)
require(stringr)
require(futile.logger)
require(redux)
require(yaml)

Script <- R6Class("Script",
	private = list(
		run.dir    = NULL,
		name       = NULL,
		start.time = NULL
	),
	public = list(
		initialize = function(run.dir = NULL, name = NULL, log.level = INFO,
		                      create.appender = FALSE) {
		  
		  if (is.null(run.dir)) {
		    stop("Carpeta de ejecución indefinida");
		  } else if (! dir.exists(run.dir)) {
		    stop("Carpeta de ejecución inexistente");
		  }
		  
		  if (is.null(name) || (length(name) == 0)) {
		    stop("Debe indicar un nombre para el script")
		  }
		  
		  # Se extrae la "/" al final de run.dir
		  if (stringr::str_sub(run.dir, -1) == "/") {
		    run.dir = stringr::str_sub(run.dir, 1, -2)
		  }
		  
		  private$run.dir <- run.dir
		  private$name    <- name
		  
		  # Se toma el log level de la variable de entorno LOG_LEVEL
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
		  
		  # Se establece log level para ROOT logger
		  futile.logger::flog.threshold(threshold = log.level)
		  
		  # Se inicializa el logger
		  appender <- NULL
		  if (create.appender) {
		    appender <- futile.logger::appender.tee(
		      paste0(private$run.dir, "/", private$name, ".log"))
		  }
		  layout <- futile.logger::layout.format('[~l] [~t] ~m')
		  futile.logger::flog.logger(name = private$name, threshold = log.level,
		                             layout = layout, appender = appender)
		  
		  # Se informa el log level para el script iniciado
		  futile.logger::flog.info(
		    msg = paste0("Log level del script ", private$name,
		                 ": ", names(log.level)),
		    name = private$name)
		},
		
		getRunDir = function() {
		  return (private$run.dir)
		},
		setRunDir = function(run.dir) {
		  private$run.dir <- run.dir
		},
		
		getName = function() {
		  return (private$name)
		},
		setName = function(name) {
		  private$name <- name
		},
		
		getPidFile = function() {
		  return (paste0(private$run.dir, "/", private$name, ".pid"))
		},
		
		getPid = function() {
		  if (redux::redis_available()) {
		    r <- redux::hiredis()
		    pid.str <- r$GET(private$name)  # NULL si no existe en redis
		    if (!is.null(pid.str)) {
		      return (as.integer(pid.str))
		    } else {
		      return (NULL)
		    }
		  } else {
		    pid.file <- self$getPidFile()
		    if (file.exists(pid.file)) {
		      return (as.integer(readLines(con = pid.file, n = 1, warn = FALSE)))
		    } else {
		      return (NULL)
		    }
		  }
		},
		
		isRunning = function() {
		  return (! is.null(self$getPid()))
		},
		
		assertNotRunning = function() {
		  if (self$isRunning()) {
		    self$error(paste0("Se esperaba que el script ", self$getName(),
		                      " no esté ejecutándose, pero actualmente está",
		                      " corriendo con PID ", self$getPid()))
		  }
		},
		
		start = function() {
		  pid <- self$getPid()
		  if (is.null(pid)) {
		    pid <- Sys.getpid()
		    if (redux::redis_available()) {
		      r <- redux::hiredis()
		      r$SET(private$name, pid)
		    } else {
		      pid.file <- self$getPidFile()
		      writeLines(text = as.character(pid), con = pid.file)
		    }
		    private$start.time <<- Sys.time()
		    self$info(paste0("Iniciando script ", private$name,
		                     " con PID ", pid))
		  } else {
		    self$error(paste0("El script actualmente esta corriendo",
		                      " con PID ", pid))
		  }
		},
		
		stop = function(run.config = NULL) {
		  pid <- self$getPid()
		  if (! is.null(pid)) {
		    if (redux::redis_available()) {
		      r <- redux::hiredis()
		      r$DEL(private$name)
		    } else {
		      pid.file <- self$getPidFile()
		      file.remove(pid.file)
		    }
		    self$info(paste0("Finalizando script ", private$name))
		    if (! is.null(run.config)) {
		      self$setRunConfig(run.config)
		    }
		    base::invisible(futile.logger::flog.remove(private$name))
		  } else {
		    self$error("El script no estaba actualmente corriendo")
		  }
		},
		
		getStartTime = function() {
		  return (private$start.time)
		},
		
		getRunConfigFile = function() {
		  return (paste0(private$run.dir, "/", private$name, ".run"))
		},
		
		getRunConfig = function() {
		  config.file <- self$getRunConfigFile()
		  if (file.exists(config.file)) {
		    return (yaml::yaml.load_file(config.file))
		  } else {
		    return (list())
		  }
		},
		
		setRunConfig = function(run.config) {
		  config.file     <- self$getRunConfigFile()
		  run.config.yaml <- yaml::as.yaml(run.config)
		  return (base::write(x = run.config.yaml, file = config.file,
		                      ncolumns = 1, append = FALSE))
		},
		
		getLogLevel = function() {
		  log.level <- futile.logger::INFO
		  switch(futile.logger::flog.threshold(),
		    TRACE = { log.level <- futile.logger::TRACE },
		    DEBUG = { log.level <- futile.logger::DEBUG },
		    INFO = { log.level <- futile.logger::INFO },
		    WARN = { log.level <- futile.logger::WARN },
		    WARNING = { log.level <- futile.logger::WARN },
		    ERROR = { log.level <- futile.logger::ERROR },
		    FATAL = { log.level <- futile.logger::FATAL })
		  return(log.level)
		},
		
		debug = function(mensaje) {
		  futile.logger::flog.debug(msg = mensaje, name = private$name)
		},
		
		info = function(mensaje) {
		  futile.logger::flog.info(msg = mensaje, name = private$name)
		},
		
		warn = function(mensaje) {
		  futile.logger::flog.warn(msg = mensaje, name = private$name)
		},
		
		error = function(mensaje, abort.execution = TRUE) {
		  futile.logger::flog.error(msg = mensaje, name = private$name)
		  if (abort.execution) base::stop("Abortando ejecucion")
		},
		
		cleanDirectory = function(directory) {
		  for (path in list.files(path = directory, full.names = TRUE)) {
		    base::unlink(x = path, recursive = TRUE)
		  }
		}
	)
)
