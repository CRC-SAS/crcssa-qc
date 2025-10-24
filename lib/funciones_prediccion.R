PredecirValores <- function(estaciones, registros.diarios, omm_central_id, config) {
  # Geolocalizar estacion central
  datos.central   <- estaciones %>%
    dplyr::filter(omm_id == omm_central_id)
  # spdf.prediccion <- sp::SpatialPointsDataFrame(coords = sf::st_coordinates(datos.central), 
  #                                               data = sf::st_set_geometry(datos.central, NULL),
  #                                               proj4string = sp::CRS(sf::st_crs(datos.central)$proj4string))
  # Esto hace lo mismo que las línea previas comentadas, sin embargo, se opta
  # por esta versión porque usando la anterior, gstat::idw identifica la proyección
  # de spdf.prediccion y de registros.vecinas (dataframe calculado más adelante, a
  # partir de estaciones, utilizando sf::as_Spatial()), como objetos con proyecciones
  # diferentes, y por lo tanto, devuelve como predicciones solo NAs.
  spdf.prediccion <- datos.central %>%
    sf::as_Spatial()
  
  # Generar combinaciones a predecir
  combinaciones <- registros.diarios %>%
    dplyr::filter(omm_id == omm_central_id) %>%
    dplyr::filter(! is.na(valor)) %>%
    dplyr::arrange(variable_id, fecha) %>%
    dplyr::select(variable_id, fecha)
  
  # Realizar predicciones
  predicciones  <- purrr::pmap_dfr(
    .l = combinaciones,
    .f = function(variable_id, fecha) {
      # Dado un dia y una variable, interpolar el dato de la estacion central
      registros.fecha.variable <- registros.diarios %>%
        dplyr::filter(fecha == !! fecha & variable_id == !! variable_id & ! is.na(valor)) %>%
        dplyr::select(omm_id, valor)
      valor.central            <- registros.fecha.variable %>%
        dplyr::filter(omm_id == omm_central_id) %>%
        dplyr::pull(valor)
      registros.vecinas <- estaciones %>%
        dplyr::inner_join(dplyr::filter(registros.fecha.variable, omm_id != omm_central_id), by = c("omm_id"))
      
      if ((length(valor.central) == 1) && (nrow(registros.vecinas) >= config$min_estaciones_prediccion)) {
        # Geolocalizar valores de estaciones vecinas
        registros.vecinas %<>%
          dplyr::select(valor) %>%
          sf::as_Spatial()
        
        # Prediccion con IDW
        prediccion.central.idw <- NA
        tryCatch({
          valores.idw            <- gstat::idw(formula = valor ~ 1, locations = registros.vecinas, newdata = spdf.prediccion,
                                               debug.level = 0)
          prediccion.central.idw <- valores.idw$var1.pred  
        }, error = function(e) {
          prediccion.central.idw <- NA
        })
        
        return (data.frame(omm_id = omm_central_id, fecha = fecha, variable_id = variable_id, 
                           valor_prediccion = prediccion.central.idw, stringsAsFactors = FALSE))
      } else {
        # No hay dato de la estacion central o la cantidad de vecinos es menor a la minima
        # No se predice nada y se devuelve NULL
        return (NULL)
      }    
    }
  )
  
  return (predicciones)
}

CalcularEstadisticasDiferencias <- function(predicciones, config) {
  estadisticas <- predicciones %>%
    # Agrupar por omm_id, mes, variable_id
    dplyr::filter(! is.na(diferencia_prediccion)) %>%
    dplyr::mutate(mes = lubridate::month(fecha)) %>%
    dplyr::select(-fecha) %>%
    dplyr::group_by(omm_id, mes, variable_id) %>%
    # Calcular:
    #   - MAD 
    #   - SD
    #   - Media
    #   - Cuantiles 1, 5, 10, 25, 50, 75, 90, 95, 99 
    dplyr::summarize(MAD = stats::mad(diferencia_prediccion),
                     SD = stats::sd(diferencia_prediccion),
                     Media = base::mean(diferencia_prediccion),
                     Q5 = stats::quantile(diferencia_prediccion, probs = 0.05),
                     Q10 = stats::quantile(diferencia_prediccion, probs = 0.1),
                     Q25 = stats::quantile(diferencia_prediccion, probs = 0.25),
                     Q50 = stats::quantile(diferencia_prediccion, probs = 0.5),
                     Q75 = stats::quantile(diferencia_prediccion, probs = 0.75),
                     Q90 = stats::quantile(diferencia_prediccion, probs = 0.9),
                     Q95 = stats::quantile(diferencia_prediccion, probs = 0.95),
                     NDisponibles = dplyr::n()) %>%
    # Eliminar grupos que tengan cantidad de datos menor a la minima
    dplyr::filter(NDisponibles >= config$min_datos_estadisticas) %>%
    # Pasar a formato largo
    tidyr::gather(key = estadistico, value = valor, -omm_id, -mes, -variable_id)
  
  return (estadisticas)
}

ProcesarEstacion <- function(input.value, estacion.facade, registro.diario.facade,
                             config, script) {
  # Tomar como omm_central_id el valor de input.value
  estacion.central <- input.value %>%
    dplyr::rename(latitud = lat_dec, longitud = lon_dec, elevacion = elev) %>%
    dplyr::select(omm_id, nombre, latitud, longitud, elevacion, nivel_adm1, nivel_adm2)
  omm_central_id <- dplyr::pull(estacion.central, omm_id)
  script$info(paste0("Procesando estacion ", estacion.central$nombre, " (", estacion.central$omm_id, ")"))
  
  # Busqueda de estaciones vecinas a la central
  script$info(paste0("Buscando estaciones vecinas de ", estacion.central$nombre, " (", estacion.central$omm_id, ")"))
  estaciones.vecinas <- estacion.facade$buscarVecinas(omm_id = omm_central_id, max.distancia = config$max_distancia_vecinas,
                                                      max.dif.elevacion = config$max_diferencia_elevacion, exhaustivo = TRUE) %>%
    dplyr::rename(latitud = lat_dec, longitud = lon_dec, elevacion = elev) %>%
    dplyr::select(omm_id, nombre, latitud, longitud, elevacion, nivel_adm1, nivel_adm2, distancia, diferencia_elevacion)

  predicciones <- NULL
  if (nrow(estaciones.vecinas) >= config$min_estaciones_prediccion) {
    # Crear SF de estaciones y pasarlos a sistema de coordenadas UTM 20S
    script$info(paste0("Geolocalizando estaciones vecinas de ", estacion.central$nombre, " (", estacion.central$omm_id, ")",
                       " con una distancia maxima de ", config$max_distancia_vecinas, "km y una diferencia de elevacion",
                       " maxima de ", config$max_diferencia_elevacion, "m"))
    estaciones <- estaciones.vecinas %>%
      dplyr::select(-distancia, -diferencia_elevacion) %>%
      dplyr::bind_rows(estacion.central) %>%
      sf::st_as_sf(coords = c('longitud', 'latitud'), crs = config$proj4string$latlon) %>%
      sf::st_transform(crs = config$proj4string$utm)
    
    # Registros diarios
    script$info(paste0("Buscando datos diarios para ", estacion.central$nombre, " (", estacion.central$omm_id, ") y vecinas"))
    referencia.desde  <- as.Date(sprintf("%d-01-01", config$ano.referencia.desde))
    referencia.hasta  <- as.Date(sprintf("%d-12-31", config$ano.referencia.hasta))
    registros.diarios <- registro.diario.facade$buscar(omm_id = dplyr::pull(estaciones, omm_id),
                                                       fecha.desde = referencia.desde,
                                                       fecha.hasta = referencia.hasta) %>%
      dplyr::filter(variable_id %in% config$variables) %>%
      dplyr::select(omm_id, fecha, variable_id, valor)
    
    # Calcular predicciones espaciales y diferencias respecto al valor observado
    registros.diarios.central <- registros.diarios %>%
      dplyr::filter(omm_id == omm_central_id) %>%
      dplyr::rename(valor_observado = valor)
    if (nrow(registros.diarios.central) > 0) {
      script$info(paste0("Calculando predicciones para ", estacion.central$nombre, " (", estacion.central$omm_id, ")"))
      predicciones <- PredecirValores(estaciones, registros.diarios, omm_central_id, config)
      if (! is.null(predicciones) && (nrow(predicciones) > 0)) {
        predicciones %<>%
          dplyr::right_join(registros.diarios.central, by = c("omm_id", "fecha", "variable_id")) %>%
          dplyr::mutate(diferencia_prediccion = valor_prediccion - valor_observado)
      }
    } else {
      script$warn(paste0("No hay datos para procesar para ", estacion.central$nombre, " (", estacion.central$omm_id, ") ni sus vecinas"))
    }
  } else {
    script$warn(paste0(estacion.central$nombre, " (", estacion.central$omm_id, ") tiene menos de ", config$min_estaciones_prediccion, " vecinas. No se predice nada."))
  }
    
  # Calcular estadisticas de diferencias de predicciones
  estadisticas <- NULL
  if (! is.null(predicciones) && nrow(predicciones) > 0) {
    script$info(paste0("Calculando estadisticas de diferencias de prediccion para ", estacion.central$nombre, " (", estacion.central$omm_id, ")"))
    estadisticas <- CalcularEstadisticasDiferencias(predicciones, config)  
  }
  
  # Almacenar estadisticas
  if (! is.null(estadisticas) && nrow(estadisticas) > 0) {
    script$info(paste0("Almacenando estadisticas de diferencias de prediccion para ", estacion.central$nombre, " (", estacion.central$omm_id, ")"))
    DBI::dbWriteTable(conn = registro.diario.facade$getConnection(), name = "estadistico_diferencias_predicciones_espaciales", 
                      value = estadisticas, append = TRUE, row.names = FALSE)
  }
  
  return (NULL)
}
