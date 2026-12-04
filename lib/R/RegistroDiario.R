require(R6)
require(dplyr)
require(dbplyr)
require(magrittr)
require(tidyr)
require(DBI)
require(lubridate)
require(purrr)

RegistroDiarioFacade <- R6Class("RegistroDiarioFacade",
	inherit = Facade,
	public = list(
		initialize = function(conn) {
		  private$conn <- conn
		},

		buscar = function(omm_id = NULL, variable_id = NULL, estado.registro = NULL,
		                  fecha.desde = NULL, fecha.hasta = NULL, con.estado.variable = FALSE) {
		  # a. Buscar registros por estacion y estado de registro
		  filtros.ancho   <- list(omm_id = omm_id, estado = estado.registro)
		  registros.ancho <- private$filtrar(dplyr::tbl(src = private$conn, dbplyr::in_schema('public', 'estacion_registro_diario')), 
		                                     filtros.ancho)
		  
		  # b. Filtrar por fecha desde y hasta de ser necesario
		  if (! is.null(fecha.desde)) {
		    registros.ancho <- registros.ancho %>%
		      dplyr::filter(fecha >= fecha.desde)
		  }
		  if (! is.null(fecha.hasta)) {
		    registros.ancho <- registros.ancho %>%
		      dplyr::filter(fecha <= fecha.hasta)
		  }
		  registros.ancho <- dplyr::collect(registros.ancho)
		  
		  # c. Pasar a tabla larga y filtrar por variable si es necesario
		  filtros.largo   <- list(variable_id = variable_id)
		  registros.largo <- tidyr::gather(data = registros.ancho, key = 'variable_id', value = valor, 
		                                   -omm_id, -fecha, -estado, -num_observaciones) %>%
		    private$filtrar(., filtros.largo)

		  # d. Ordenar por omm_id, fecha
		  registros.largo   <- dplyr::arrange(registros.largo, omm_id, fecha)
		  registros.diarios <- dplyr::collect(registros.largo)
		  
		  # e. Agregar el estado de las variables
		  if (con.estado.variable) {
		    # Estados posibles:
		    # Aprobado     = A
		    # Sospechoso   = S
		    # Faltante     = F
		    # Ratificado   = R
		    # Corregido    = C
		    # Eliminado    = E
		    # NoCorregible = N
		    
		    # i. Buscar registros de estado
		    filtros.variable <- list(omm_id = omm_id, variable = variable_id)
		    registros.estado <- private$filtrar(dplyr::tbl(src = private$conn, dbplyr::in_schema('public', 'estacion_variable_estado')), 
		                                        filtros.variable) %>%
		      dplyr::rename(variable_id = variable) %>%
		      dplyr::mutate(estado = as.character(estado)) %>%
		      dplyr::select(omm_id, fecha, variable_id, estado) %>%
		      dplyr::collect()
		    
		    # ii. Hacer join. Por default, el estado es aprobado.
		    registros.diarios <- registros.diarios %>%
		      dplyr::rename(estado_registro = estado) %>%
		      dplyr::left_join(registros.estado, by = c("omm_id", "fecha", "variable_id")) %>%
		      dplyr::mutate(estado = dplyr::if_else(is.na(estado) & (estado_registro != "P"), 'A', estado)) %>%
		      dplyr::select(-estado_registro)
		  }

		  # f. Seleccionar columnas a retornar
		  registros.diarios <- registros.diarios %>%
		    dplyr::select(omm_id, fecha, variable_id, estado, valor, num_observaciones)

		  return (registros.diarios)
		},

		buscarResultadosTests = function(omm_id = NULL, variable_id = NULL, fecha.desde = NULL, fecha.hasta = NULL) {
		  
		  # 1. Buscar registros diarios
		  registros_diarios <- dplyr::tbl(
		    src = private$conn, from = dbplyr::in_schema('public', 'estacion_registro_diario'))
		  # 1.1. Filtrar por estación o estaciones
		  registros_diarios <- private$filtrar(
		    registros = registros_diarios, filtros = list(omm_id = omm_id))
		  # 1.2. Filtrar por fechas  
		  if (! is.null(fecha.desde))
		    registros_diarios <- registros_diarios %>%
		      dplyr::filter(fecha >= fecha.desde)
		  if (! is.null(fecha.hasta))
		    registros_diarios <- registros_diarios %>%
		      dplyr::filter(fecha <= fecha.hasta)
		  # 1.3. Convertir formato ancho a formato largo
		  registros_diarios <- tidyr::pivot_longer(
		    data = registros_diarios,
		    cols = -c(omm_id, fecha, estado),
		    names_to = 'variable',
		    values_to = 'valor')
		  # 1.4. Filtrar por variable o variables
		  registros_diarios <- private$filtrar(
		    registros = registros_diarios, filtros = list(variable = variable_id))
		  # 1.5. Leer datos de la Base de Datos
		  registros_diarios <- dplyr::collect(registros_diarios)
		  
		  # 1.6. Renombrar y seleccionar columnas
		  registros_diarios <- registros_diarios %>%
		    dplyr::rename(estado_global = 'estado', valor_actual = 'valor') %>%
		    dplyr::select(omm_id, fecha, variable, valor_actual, estado_global)
		  
		  # 1.7. Mejorar descripción de los estados
		  registros_diarios <- registros_diarios %>%
		    dplyr::mutate(
		      estado_global = dplyr::case_when(
		        estado_global == 'P' ~ 'Pendiente',
		        estado_global == 'D' ~ 'Dudoso',
		        estado_global == 'V' ~ 'Validado',
		        estado_global == 'R' ~ 'Revisado',
		        TRUE ~ NA_character_)
		      )
		  
		  # 2. Buscar estados de las variable
		  estado_variables <- dplyr::tbl(
		    src = private$conn, from = dbplyr::in_schema('public', 'estacion_variable_estado'))
		  # 2.1. Filtrar por estación o estaciones
		  estado_variables <- private$filtrar(
		    registros = estado_variables, filtros = list(omm_id = omm_id))
		  # 2.2. Filtrar por fechas  
		  if (! is.null(fecha.desde))
		    estado_variables <- estado_variables %>%
		      dplyr::filter(fecha >= fecha.desde)
		  if (! is.null(fecha.hasta))
		    estado_variables <- estado_variables %>%
		      dplyr::filter(fecha <= fecha.hasta)
		  # 2.3. Filtrar por variable o variables
		  estado_variables <- private$filtrar(
		    registros = estado_variables, filtros = list(variable = variable_id))
		  # 2.4. Leer datos de la Base de Datos
		  estado_variables <- dplyr::collect(estado_variables)
		  
		  # 2.5. Renombrar y seleccionar columnas
		  estado_variables <- estado_variables %>%
		    dplyr::rename(estado_variable = 'estado', valor_original = 'valor') %>%
		    dplyr::select(omm_id, fecha, variable, valor_original, estado_variable)
		  
		  # 2.6. Mejorar descripción de los estados
		  estado_variables <- estado_variables %>%
		    dplyr::mutate(
		      estado_variable = dplyr::case_when(
		        estado_variable == 'A' ~ 'Aprobado',
		        estado_variable == 'S' ~ 'Sospechoso',
		        estado_variable == 'F' ~ 'Faltante',
		        estado_variable == 'R' ~ 'Ratificado',
		        estado_variable == 'C' ~ 'Corregido',
		        estado_variable == 'E' ~ 'Eliminado',
		        estado_variable == 'N' ~ 'NoCorregible',
		        TRUE ~ NA_character_)
		      )
		  
		  # 3. Buscar resultados de los tests
		  resultado_tests <- dplyr::tbl(
		    src = private$conn, from = dbplyr::in_schema('public', 'estacion_variable_test'))
		  # 3.1. Filtrar por estación o estaciones
		  resultado_tests <- private$filtrar(
		    registros = resultado_tests, filtros = list(omm_id = omm_id))
		  # 3.2. Filtrar por fechas  
		  if (! is.null(fecha.desde))
		    resultado_tests <- resultado_tests %>%
		      dplyr::filter(fecha >= fecha.desde)
		  if (! is.null(fecha.hasta))
		    resultado_tests <- resultado_tests %>%
		      dplyr::filter(fecha <= fecha.hasta)
		  # 3.3. Filtrar por variable o variables
		  resultado_tests <- private$filtrar(
		    registros = resultado_tests, filtros = list(variable = variable_id))
		  # 3.4. Leer datos de la Base de Datos
		  resultado_tests <- dplyr::collect(resultado_tests)
		  
		  # 3.5. Se transforman los resultados de los tests en registros anchos
		  resultado_tests <- resultado_tests %>%
		    dplyr::mutate(test_clean = dplyr::case_when(
		      test == 'RF_01'  ~ 'RF01',
		      # Handles all your RV_01 -> RV01, CT_01 -> CT01 patterns smoothly
		      grepl('_', test) ~ gsub('_', '', test),
		      TRUE ~ test)
		    ) %>%
		    # Group to create a single row placeholder for matching entries
		    dplyr::group_by(omm_id, fecha, variable, test_clean) %>%
		    dplyr::summarize(has_test = 'X', .groups = 'drop') %>%
		    tidyr::pivot_wider(
		      names_from = test_clean,
		      values_from = has_test
		    )
		  
		  # 4. Agregar estados de las variables y resultados de los tests
		  final_data <- registros_diarios %>%
		    dplyr::left_join(estado_variables, by = c('omm_id', 'fecha', 'variable')) %>%
		    dplyr::left_join(resultado_tests, by = c('omm_id', 'fecha', 'variable'))
		  
		  # 5. Agregar tests que no aparecen en final_data
		  tests_existentes <- c(
		    'RF01',
		    'RV01', 'RV02', 'RV03', 'RV04', 'RV05', 'RV06', 'RV07',
		    'CT01', 'CT02', 'CT03', 'CT04', 'CT05', 'CT06',
		    'CEV01', 'CEV02', 'CEV03', 'CEV04', 'CEV05', 'CEV06', 'CEV07', 'CEV08', 'CEV09', 'CEV10', 'CEV11',
		    'CES01', 'CES02', 'CES03', 'CES04', 'CES05')
		  tests_faltantes <- setdiff(tests_existentes, names(final_data))
		  final_data[tests_faltantes] <- NA
		  
		  # 6. Seleccionar y ordenar columnas
		  final_data <- final_data %>%
		    dplyr::select(
		      omm_id, fecha, estado_global,
		      variable, valor_actual, valor_original, estado_variable,
		      dplyr::all_of(tests_existentes),
		      dplyr::everything()
		    )
		  
		  # 7. Retornar resultado final
		  return (final_data)
		},

		primeraFechaRegistro = function(omm_id = NULL, estado.registro = NULL) {
		  filtros   <- list(omm_id = omm_id, estado = estado.registro)
		  registros <- 
		    private$filtrar(
		      dplyr::tbl(src = private$conn, dbplyr::in_schema('public', 'estacion_registro_diario')), 
		      filtros) %>%
		    dplyr::summarise(primera.fecha = min(fecha, na.rm = TRUE)) %>%
		    dplyr::collect()
		  return (registros$primera.fecha)
		},

		ultimaFechaRegistro = function(omm_id = NULL, estado.registro = NULL) {
		  filtros   <- list(omm_id = omm_id, estado = estado.registro)
		  registros <- 
		    private$filtrar(
		      dplyr::tbl(src = private$conn, dbplyr::in_schema('public', 'estacion_registro_diario')), 
		      filtros) %>%
		    dplyr::summarise(ultima.fecha = max(fecha, na.rm = TRUE)) %>%
		    dplyr::collect()
		  return (registros$ultima.fecha)
		},

		# registros.nuevos = (omm_id, fecha, <variables>, estado, num_observaciones)
		agregarRegistrosNuevos = function(omm_id, registros.nuevos) {
		  # registros.nuevos debe ser un data.frame; si es un tibble, incluso con el
		  # unname que se hace al llamar a DBI::dbBind, DBI::dbBind falla indicando:
		  # "`params` must not be named.". Ver: https://rdrr.io/cran/RPostgres/src/R/dbBind_PqResult.R
		  registros.nuevos <- as.data.frame(registros.nuevos) %>%
		    dplyr::select(omm_id, fecha, tmax, tmin, tmed, td, pres_est, pres_nm, 
		                  prcp, hr, helio, nub, vmax_d, vmax_f, vmed, estado, 
		                  num_observaciones)
		  
		  # Obtener conexión a la DB
		  dbConn <- self$getConnection()
		  
		  # Iniciar transaccion
		  DBI::dbBegin(dbConn)
		  
		  tryCatch({
		    # Insertar nuevos datos en estacion_registro_diario actualizando los datos ya existentes
		    query <- paste0("INSERT INTO estacion_registro_diario(omm_id, fecha, tmax, tmin, tmed, td, pres_est, pres_nm, prcp, hr, helio, nub, vmax_d, vmax_f, vmed, estado, num_observaciones) ",
		                    "VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12, $13, $14, $15, $16, $17) ON CONFLICT (omm_id, fecha) ",
		                    "DO UPDATE SET tmax = EXCLUDED.tmax, tmin = EXCLUDED.tmin, tmed = EXCLUDED.tmed, td = EXCLUDED.td, pres_est = EXCLUDED.pres_est, pres_nm = EXCLUDED.pres_nm, ",
		                    "prcp = EXCLUDED.prcp, hr = EXCLUDED.hr, helio = EXCLUDED.helio, nub = EXCLUDED.nub, vmax_d = EXCLUDED.vmax_d, vmax_f = EXCLUDED.vmax_f, vmed = EXCLUDED.vmed, ",
		                    "estado = EXCLUDED.estado, num_observaciones = EXCLUDED.num_observaciones")
		    for (seq_index in seq(from = 1, to = nrow(registros.nuevos))) {
		      fila <- registros.nuevos[seq_index,]
		      self$executeRawStatement(dbConn, query, unname(fila))
		    }
	
		    # Iniciar verificaciones.
		    #    1- Primera verificación:
		    #       - No deben existir registros no pendientes luego del
		    #         primer registro pendiente de la estación!
		    #    2- Segunda verificación (SI DE CUMPLE LA PRIMERA):
		    #       - Si algún registro ya verificado es actualizado (quedando
		    #         nuevamente como pendiente), entonces es necesario borrar
		    #         las entradas correspondientes en las tablas:
		    #         estacion_variable_estado y estacion_variable_test.
		    #         O en caso de no hacerlo, hacer un rollback.
		    
		    # 1era verificación:
		    # Verificar que los registros pendientes sean contínuos. El control
		    # de calidad falla para aquellos registros con estado igual a P que
		    # estén entre registros con estado distinto de P.
		    hay_pendientes_no_continuos <- self$executeRawSelectStatement(
		      conn = dbConn,
		      query = paste0(
		        "SELECT EXISTS (",
		        "       SELECT 1",
		        "         FROM estacion_registro_diario r",
		        "        WHERE r.omm_id = ", omm_id,
		        "          AND r.fecha > (",
		        "              SELECT MIN(fecha)",
		        "                FROM estacion_registro_diario",
		        "               WHERE omm_id = r.omm_id",
		        "                 AND estado = 'P'::estado_registro",
		        "                )",
		        "          AND r.estado <> 'P'::estado_registro",
		        "  );")) %>% as.logical()
		    if (hay_pendientes_no_continuos) {
		      error_message = paste0(
		        "Se detectaron registros pendientes no consecutivos",
		        " para la estacion ", omm_id)
		      stop(error_message, call. = FALSE)
		    }
		    
		    # 2da verificación:
		    # Por diferentes motivos, como actualizar datos históricos o despla-
		    # zamientos realizados sobre los datos al ser recibidos, puede ocurrir
		    # que se actualicen datos que ya fueron verificados por el control de
		    # dcalidad. En estos casos, además de cambiar el estado en la tabla
		    # estacion_registro_diario, es necesario borrar registros de las tablas
		    # que almacenan los resultados de estos controles de calidad, de manera
		    # que los controles de calidad se puedan volver a ejecutar sin errores.
		    tablas <- c(
		      "estacion_variable_estado",
		      "estacion_variable_test")
		    for (tabla in tablas) {
		      hay_registros_por_borrar <- self$executeRawSelectStatement(
		        conn = dbConn,
		        query = paste0(
		          "SELECT EXISTS (",
		          "       SELECT 1",
		          "         FROM estacion_registro_diario r",
		          "        WHERE r.omm_id = ", omm_id,
		          "          AND EXISTS (",
		          "              SELECT 1",
		          "                FROM ", tabla, " t",
		          "               WHERE t.omm_id = r.omm_id",
		          "                 AND t.fecha = r.fecha",
		          "                )",
		          "          AND r.estado = 'P'::estado_registro",
		          "  );")) %>% as.logical()
		      if (hay_registros_por_borrar) {
		        self$executeRawStatement(
		          conn = dbConn,
		          query = paste0(
		            "DELETE ",
		            "  FROM ", tabla, " t",
		            " WHERE t.omm_id = ", omm_id,
		            "   AND EXISTS (",
		            "       SELECT 1",
		            "         FROM estacion_registro_diario r",
		            "        WHERE r.omm_id = t.omm_id",
		            "          AND r.fecha = t.fecha",
		            "          AND r.estado = 'P'::estado_registro",
		            "         );"))
		      }
		    }
		    
		    # Finalizar transaccion
		    DBI::dbCommit(dbConn)
		    
		    # Liberar conexión
		    self$releaseConnection(dbConn)
		    
		  }, error = function(e) {
		    
		    # Error en la transaccion. Hacer rollback.
		    DBI::dbRollback(conn = dbConn)
		    
		    # Liberar conexión
		    self$releaseConnection(dbConn)
		     
		    # Mostrar el error.
		    stop(e)
		    
		  })
		},
		
		# omm_id = ID OMM de la estacion cuyo datos ser van a modificar
		# registros.pendientes = (omm_id, fecha, variable_id, valor, pasa_test.*, dictamen)
		# fecha.control = fecha de ejecucion del script
		actualizarEstacion = function(omm_id, registros.pendientes, fecha.control) {
		  # i. Generar registros para estacion_variable_estado
		  #    estacion_variable_estado(omm_id, fecha, variable, valor, estado)
		  #    No se guardan los aprobados 
		  estacion.variable.estado <- registros.pendientes %>%
		    dplyr::filter(dictamen != 'A') %>%
		    dplyr::rename(estado = dictamen, variable = variable_id) %>%
		    dplyr::select(omm_id, fecha, variable, valor, estado)
		  
		  # ii. Generar registros para estacion_variable_test
		  #     estacion_variable_test = (omm_id, fecha, variable, test, valor, fecha_control) 
		  #     Solo se guardan los tests fallidos
		  estacion.variable.test <- registros.pendientes %>%
		    dplyr::select(-dictamen) %>%
		    dplyr::rename(variable = variable_id) %>%
		    tidyr::pivot_longer(names_to = 'pasa_test', values_to = 'resultado_test', 
		                        cols = dplyr::starts_with('pasa_test')) %>%
		    dplyr::filter(! is.na(resultado_test) & ! resultado_test) %>%
		    tidyr::separate(col = pasa_test, into = c('dummy', 'test'), sep = '\\.') %>%
		    dplyr::select(omm_id, fecha, variable, test, valor) %>%
		    dplyr::mutate(fecha_control = fecha.control)
		  
		  # iii. Generar registros para estacion_registro_diario
		  #      Las variables que figuran con estado N deben guardarse como faltantes
		  #      Se debe generar el dictamen a nivel de fecha.
		  #      Si hay al menos un dictamen S => el estado es D
		  #      Sino, si hay al menos un dictamen N => el estado es R
		  #      Sino, el estado es V
		  fechas    <- registros.pendientes %>%
		    dplyr::distinct(fecha) %>%
		    dplyr::arrange(fecha) %>%
		    dplyr::pull(fecha)
		  variables <- dplyr::tbl(src = private$conn, dbplyr::in_schema('public', 'variable')) %>%
		    dplyr::arrange(orden_columna) %>%
		    dplyr::collect() %>%
		    dplyr::pull(id)
		  
		  # Primero genero los dictamenes para cada fecha
		  estacion.registro.diario.estado <- purrr::map_dfr(
		    .x = fechas,
		    .f = function(una.fecha) {
		      estados.variable <- registros.pendientes %>%
		        dplyr::filter(fecha == una.fecha) %>%
		        dplyr::pull(dictamen)
		      if (length(estados.variable) > 0) {
		        if (any('S' == estados.variable, na.rm = TRUE)) {
		          estado.registro <- 'D'
		        } else if (any('N' == estados.variable, na.rm = TRUE)) {
		          estado.registro <- 'R'
		        } else {
		          estado.registro <- 'V'
		        }
		      } else {
		        estado.registro <- 'V'
		      }
		      
		      return (data.frame(omm_id = omm_id, fecha = una.fecha, estado = estado.registro, stringsAsFactors = FALSE))
		    }
		  ) %>% as.data.frame()
		  
		  # Ahora busco las variables con estado N para reemplazar su valor por NA
		  # estacion.registro.diario.faltantes <- registros.pendientes %>%
		  #   dplyr::filter(dictamen == 'N') %>%
		  #   dplyr::select(omm_id, fecha, variable_id) %>%
		  #   as.data.frame()
		  # OBS: por indicación de Maru Skansi (mms@smn.gob.ar) y Hernan Veiga (hernan.veiga@smn.gob.ar)
		  #      ya no se reemplazan por NA los valores de las variables con estado N (no corregibles)
		  
		  # iv. Ya se tiene toda la informacion necesaria preparada para la actualizacion
		  #     Se inicia una transaccion y se realizan las operaciones en un bloque tryCatch
		  
		  # Obtener conexión a la DB
		  dbConn <- self$getConnection()
		  
		  # Iniciar transaccion
		  DBI::dbBegin(dbConn)
		  
		  tryCatch({
		    # v. Insertar datos de estaciones_variable_estado
		    if (nrow(estacion.variable.estado) > 0) {
		      DBI::dbWriteTable(
		        conn = dbConn,
		        name = "estacion_variable_estado",
		        value = estacion.variable.estado,
		        append = TRUE, row.names = FALSE)
		    }
		    
		    # vi. Insertar datos de estaciones_variable_test
		    if (nrow(estacion.variable.test) > 0) {
		      DBI::dbWriteTable(
		        conn = dbConn,
		        name = "estacion_variable_test",
		        value = estacion.variable.test,
		        append = TRUE, row.names = FALSE)
		    }
		    
		    # vii. Actualizar estados de registros diarios
		    for (i in seq_len(nrow(estacion.registro.diario.estado))) {
		      omm_id <- estacion.registro.diario.estado[i, "omm_id"]
		      fecha  <- estacion.registro.diario.estado[i, "fecha"]
		      estado <- estacion.registro.diario.estado[i, "estado"]
		      self$executeRawStatement(
		        conn = dbConn,
		        query = "UPDATE estacion_registro_diario SET estado = $1 WHERE omm_id = $2 and fecha = $3",
		        parameters = list(estado, omm_id, fecha))
		    }
		    
		    # viii. Borrar valores no corregibles
		    # for (i in seq_len(nrow(estacion.registro.diario.faltantes))) {
		    #   omm_id      <- estacion.registro.diario.faltantes[i, "omm_id"]
		    #   fecha       <- estacion.registro.diario.faltantes[i, "fecha"]
		    #   variable_id <- estacion.registro.diario.faltantes[i, "variable_id"]
		    #   self$executeRawStatement(
		    #     conn = dbConn,
		    #     query = paste0("UPDATE estacion_registro_diario SET ", variable_id, " = $1 WHERE omm_id = $2 AND fecha = $3"),
		    #     parameters = list(NA, omm_id, fecha)) 
		    # }
		    # OBS: por indicación de Maru Skansi (mms@smn.gob.ar) y Hernan Veiga (hernan.veiga@smn.gob.ar)
		    #      ya no se reemplazan por NA los valores de las variables con estado N (no corregibles)
	
		    # ix. Iniciar verificaciones.
		    #    1- Primera verificación:
		    #       - No deben existir registros no pendientes luego del
		    #         primer registro pendiente de la estación!
		    #    2- Segunda verificación (SI DE CUMPLE LA PRIMERA):
		    #       - Si algún registro ya verificado es actualizado (quedando
		    #         nuevamente como pendiente), entonces es necesario borrar
		    #         las entradas correspondientes en las tablas:
		    #         estacion_variable_estado y estacion_variable_test.
		    #         O en caso de no hacerlo, hacer un rollback.
		    
		    # 1era verificación:
		    # Verificar que los registros pendientes sean contínuos. El control
		    # de calidad falla para aquellos registros con estado igual a P que
		    # estén entre registros con estado distinto de P.
		    hay_pendientes_no_continuos <- self$executeRawSelectStatement(
		      conn = dbConn,
		      query = paste0(
		        "SELECT EXISTS (",
		        "       SELECT 1",
		        "         FROM estacion_registro_diario r",
		        "        WHERE r.omm_id = ", omm_id,
		        "          AND r.fecha > (",
		        "              SELECT MIN(fecha)",
		        "                FROM estacion_registro_diario",
		        "               WHERE omm_id = r.omm_id",
		        "                 AND estado = 'P'::estado_registro",
		        "                )",
		        "          AND r.estado <> 'P'::estado_registro",
		        "  );")) %>% as.logical()
		    if (hay_pendientes_no_continuos) {
		      error_message = paste0(
		        "Se detectaron registros pendientes no consecutivos",
		        " para la estacion ", omm_id)
		      stop(error_message, call. = FALSE)
		    }
		    
		    # 2da verificación:
		    # Por diferentes motivos, como actualizar datos históricos o despla-
		    # zamientos realizados sobre los datos al ser recibidos, puede ocurrir
		    # que se actualicen datos que ya fueron verificados por el control de
		    # dcalidad. En estos casos, además de cambiar el estado en la tabla
		    # estacion_registro_diario, es necesario borrar registros de las tablas
		    # que almacenan los resultados de estos controles de calidad, de manera
		    # que los controles de calidad se puedan volver a ejecutar sin errores.
		    tablas <- c(
		      "estacion_variable_estado",
		      "estacion_variable_test")
		    for (tabla in tablas) {
		      hay_registros_por_borrar <- self$executeRawSelectStatement(
		        conn = dbConn,
		        query = paste0(
		          "SELECT EXISTS (",
		          "       SELECT 1",
		          "         FROM estacion_registro_diario r",
		          "        WHERE r.omm_id = ", omm_id,
		          "          AND EXISTS (",
		          "              SELECT 1",
		          "                FROM ", tabla, " t",
		          "               WHERE t.omm_id = r.omm_id",
		          "                 AND t.fecha = r.fecha",
		          "                )",
		          "          AND r.estado = 'P'::estado_registro",
		          "  );")) %>% as.logical()
		      if (hay_registros_por_borrar) {
		        self$executeRawStatement(
		          conn = dbConn,
		          query = paste0(
		            "DELETE ",
		            "  FROM ", tabla, " t",
		            " WHERE t.omm_id = ", omm_id,
		            "   AND EXISTS (",
		            "       SELECT 1",
		            "         FROM estacion_registro_diario r",
		            "        WHERE r.omm_id = t.omm_id",
		            "          AND r.fecha = t.fecha",
		            "          AND r.estado = 'P'::estado_registro",
		            "         );"))
		      }
		    }
		    
		    # Finalizar transaccion
		    DBI::dbCommit(dbConn)
		    
		    # Liberar conexión
		    self$releaseConnection(dbConn)
		    
		    
		  }, error = function(e) {
		    
		    # Error en la transaccion. Hacer rollback.
		    DBI::dbRollback(conn = dbConn)
		    
		    # Liberar conexión
		    self$releaseConnection(dbConn)
		     
		    # Mostrar el error.
		    stop(e)
		    
		  })
		},
		
		cantidadDiasSecos = function(omm_id, fecha, max_dias_previos, umbral_prcp_dia_seco = 0.1) {
		  # 1. Buscar datos de precipitacion hasta desde fecha - max_dias_previos hasta fecha inclusive
		  #    Aquellos dias con precipitacion menor al umbral, marcarlos como secos
		  fecha.hasta  <- fecha
		  fecha.desde  <- fecha - lubridate::days(max_dias_previos)
		  seq.fechas   <- data.frame(fecha = seq(from = fecha.desde, to = fecha.hasta, by = 'days'))
		  diasSecosInc <- self$buscar(omm_id = omm_id, variable_id = 'prcp',
		                              fecha.desde = fecha.desde, fecha.hasta = fecha.hasta) %>%
		    dplyr::mutate(seco = (valor < umbral_prcp_dia_seco)) %>%
		    dplyr::select(omm_id, fecha, seco)
		  diasSecos    <- purrr::map_dfr(
		    .x = unique(dplyr::pull(diasSecosInc, omm_id)),
		    .f = function(omm.id) {
		      diasSecosCompletos <- diasSecosInc %>%
		        dplyr::filter(omm_id == omm.id) %>%
		        dplyr::right_join(seq.fechas, by = c("fecha")) %>%
		        dplyr::mutate(omm_id = omm.id)
		      return (diasSecosCompletos)
		    }
		  )
		  
		  # 2. Para cada estacion, contar la cantidad de dias secos
		  cantDiasSecos <- purrr::map_dfr(
		    .x = omm_id,
		    .f = function(omm.id) {
		      # Por defualt, asumo que no hay ningun dato para la estacion
		      cantidad <- NA
		      exacto   <- NA
		      
		      # Realizo la evaluacion de dias secos/humedos
		      diasSecosEstacion <- dplyr::filter(diasSecos, omm_id == omm.id)
		      if (! is.null(diasSecosEstacion) && (nrow(diasSecosEstacion) > 0)) {
		        secuencias <- base::rle(diasSecosEstacion$seco)
		        eventos    <- secuencias$values
		        duraciones <- secuencias$lengths
		        if (length(eventos) > 0) {
		          ultimo.evento.es.seco <- eventos[length(eventos)]
		          if (! is.na(ultimo.evento.es.seco)) {
		            if (ultimo.evento.es.seco) {
		              if (length(eventos) == 1) {
		                # Todos los dias fueron secos. Como se le puso un limite a la busqueda, no podemos asegurar
		                # la cantidad de dias secos que hubo. Se pone como cantidad el limite y se indica que 
		                # el valor retornado no es exacto (lo que si se puede asegurar que hay AL MENOS max_dias_previos secos)
		                cantidad <- max_dias_previos
		                exacto   <- FALSE
		              } else {
		                # Si el evento anterior fue humedo, entonces la cantidad de dias humedos es exacta.
		                # Sino (el evento anterior fue NA), entonces la cantidad de dias humedos no es exacta.
		                anterior.evento.es.seco <- eventos[length(eventos)-1]
		                cantidad                <- duraciones[length(duraciones)]
		                exacto                  <- ! is.na(anterior.evento.es.seco)
		              }
		            } else {
		              # Los ultimos dias llovio. Hay 0 dias secos
		              cantidad <- 0
		              exacto   <- TRUE
		            }
		          }
		        }
		      }
		      
		      return (data.frame(omm_id = omm.id, cantidad = cantidad, exacto = exacto))
		    }
		  )
		  return (cantDiasSecos)
		}
	)
)
