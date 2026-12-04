require(R6)
require(stringr)
require(futile.logger)
require(redux)
require(yaml)

Script <- R6Class("Script",
	private = list(
		name        = NULL,
		runtime.dir = NULL,
		start.time  = NULL
	),
	public = list(
		initialize = function(
		  name = NULL,
		  log.level = INFO,
		  create.appender = FALSE
		) {

		  # Leer runtime desde QCD_RUNTIME
		  runtime <- Sys.getenv(
		    x = "QCD_RUNTIME", unset = "")
		  if (! nzchar(runtime))
		    stop("QCD_RUNTIME debe estar definida")
		  runtime.dir <- file.path(runtime)

		  # Se extrae la "/" al final de runtime.dir
		  if (endsWith(runtime.dir, "/")) {
		    runtime.dir <- stringr::str_sub(runtime.dir, 1, -2)
		  }

		  # Se crea la carpeta de ejecución si no existe
		  if (! dir.exists(runtime.dir)) {
		    dir.create(runtime.dir, recursive = TRUE)
		  }

		  # Se verifica que la carpeta de ejecución exista
		  if (! dir.exists(runtime.dir)) {
		    stop("Carpeta de ejecución inexistente")
		  }

		  # Se verifica que name esté definido
		  if (is.null(name) || (length(name) == 0)) {
		    stop("Debe indicar un nombre para el script")
		  }
		  
		  private$name        <- name
		  private$runtime.dir <- runtime.dir
		  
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
		    log.file <- file.path(
		        self$getLogDir(), paste0(private$name, ".log"))
		    cat("", file = log.file)  # truncar pre-existentes
		    appender <- futile.logger::appender.tee(log.file)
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
		
		getName = function() {
		  return (private$name)
		},
		setName = function(name) {
		  private$name <- name
		},
		
		getRuntimeDir = function() {
		  return (private$runtime.dir)
		},
		setRuntimeDir = function(runtime.dir) {
		  private$runtime.dir <- runtime.dir
		},
		
		getPidDir = function() {
		  pids.dir <- file.path(private$runtime.dir, "pids")
		  dir.create(pids.dir, recursive = TRUE, showWarnings = FALSE)
		  return(pids.dir)
		},

		getPidFile = function() {
		  pid.dir <- self$getPidDir()
		  return(file.path(pid.dir, paste0(private$name, ".pid")))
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
		
		start = function(stop.on.existing.pid = TRUE) {
		  pid <- self$getPid()
		  if (is.null(pid) || ! stop.on.existing.pid) {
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
		
		getRunDir = function() {
		  runs.dir <- file.path(private$runtime.dir, "runs")
		  dir.create(runs.dir, recursive = TRUE, showWarnings = FALSE)
		  return(runs.dir)
		},
		
		getRunConfigFile = function() {
		  runs.dir <- self$getRunDir()
		  return(file.path(runs.dir, paste0(private$name, ".run")))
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
		
		getLogDir = function() {
		  logs.dir <- file.path(private$runtime.dir, "logs")
		  dir.create(logs.dir, recursive = TRUE, showWarnings = FALSE)
		  return(logs.dir)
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
