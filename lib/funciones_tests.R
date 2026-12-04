
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- Tests de Control de Calidad para datos de Estaciones Convencionales
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#




# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- Funciones para producir dictamenes de calidad para un registro y variable
# --- en base a una serie de tests individuales ----
# ------------------------------------------------------------------------------
# -----------------------------------------------------------------------------#

# -----------------------------------------------------------------------------#
# --- Determina si ningun test falla. NA no es falla ----

SinFallasTests <- function(...) {
  resultados <- list(...)
  if (length(resultados) > 0) {
    sin.fallas <- purrr::pmap(
      .l = resultados,
      .f = function(...) {
        resultado <- unlist(list(...))
        return (all(resultado, na.rm = TRUE))
      }
    ) %>% unlist()
    
    return (sin.fallas)
  } else {
    stop("Debe ingresar al menos un parametro")
  }
}

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de funcion GenerarDictamenRegistroVariable() ----

# si el valor de la vairable es NA entonces el dictamen es N (no corregible), 
# si el valor de la variable no es NA me fijo en los tests!!
#   si no falla ningún test el dictamen es aprobado (A)
#   si falla algún test hay 2 posibilidades:
#     si la variable es principal,  el dictamen es sospechosa    (S)
#     si la variable es secundaria, el dictamen es no corregible (N)
# OBS:
#     variables principales: tmax, tmin y prcp 
#     variables secundarias: las demás
#   

GenerarDictamenRegistroVariable <- function(variable_id, valor, ...) {
  
  if (is_empty(variable_id) & is_empty(valor)) return(NA)
  
  sin.fallas <- SinFallasTests( ... )  
  
  dictamen   <- purrr::pmap(
    .l = list(variable_id, valor, sin.fallas),
    .f = function(variable_id, valor, sin.fallas) {
      if (is.na(valor)) {
        # El valor es NA
        return ('N')
      } else if (sin.fallas) {
        # No falla ningun test
        return ('A')
      } else {
        # Falla algun test y la variable es principal
        if (variable_id %in% c("tmax", "tmin", "prcp")) return("S")
        # Falla algun test y la variable es secundaria
        else return("N")
      }
    }) %>% unlist()
  
  return (dictamen)
} # Fin de funcion GenerarDictamenRegistroVariable()

# ------------------------------------------------------------------------------




# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- Definicion de funcion para realizar controles de calidad
# --- en una estacion determinada por el parametro "input.value ----

ControlCalidadDatosEstacionConvencional <- function(input.value, script, config, 
                                                    registro.diario.facade, 
                                                    estacion.facade, estadistico.facade) {
  # Obtener estacion a procesar
  estacion <- input.value
  
  # Reportar cual es la estación a procesar
  script$info(glue::glue(
    "Controlando calidad de estacion {estacion$nombre} ({estacion$omm_id})"))
  

  # Determinar cuales son las fechas para las que es necesario ejecutar el control
  fecha.primer.pendiente <- registro.diario.facade$primeraFechaRegistro(
    omm_id = estacion$omm_id, estado.registro = "P")
  fecha.ultimo.pendiente <- registro.diario.facade$ultimaFechaRegistro(
    omm_id = estacion$omm_id, estado.registro = "P")

  
  # Si ambas fechas son NA, entonces no hay nada pendiente 
  if (is.na(fecha.primer.pendiente) && is.na(fecha.ultimo.pendiente)) {
    # Reportar que no hay registros pendientes
    script$info(glue::glue(
      "La estación {estacion$nombre} ({estacion$omm_id}) no",
      " tiene registros/variables pendientes de control."))
    # Pasar a la proxima estacion
    return (NULL)
  }

  
  # Buscar registros historicos (para calcular estadisticos) 
  registros.historicos <- registro.diario.facade$buscar(omm_id = estacion$omm_id)
  # Reportar cantidad de registros históricos
  script$info(glue::glue(
    "La estación {estacion$nombre} ({estacion$omm_id}) tiene",
    " {nrow(registros.historicos)} registros/variables históricos para",
    " el cálculo de estadísticos."))
      
  # Buscar estaciones vecinas
  estaciones.vecinas <- estacion.facade$buscarVecinas(
    omm_id = estacion$omm_id,
    max.distancia = config$params$vecinos$max_distancia,
    max.dif.elevacion = config$params$vecinos$max_diferencia_elevacion)
  # Reportar cantidad de estaciones vecinas
  script$info(glue::glue(
    "La estación {estacion$nombre} ({estacion$omm_id}) tiene",
    " {nrow(estaciones.vecinas)} estaciones vecinas."))
  
  
  # Definir las fechas para las cuales se debe procesar el control de caliddad
  fechas.procesables <- seq(
    from = fecha.primer.pendiente, to = fecha.ultimo.pendiente, by = 'days')
  
  
  # Para ahorrar recursos, se define en el archivo de configuración la cantidad
  # máxima de días a controlar simultáneamente. Esto porque cuando más días se
  # controlan simultáneamente mas RAM consume el proceso de control de calidad.
  
  # Calcular cuantas veces cabe la ventana de N dias en la cantidad de fechas
  # procesables. Esto va a permitir ejecutar la agregación 
  n.iter = length(fechas.procesables) %/% config$params$max.dias.ventana.control
  if (length(fechas.procesables) %% config$params$max.dias.ventana.control > 0)
    n.iter = n.iter + 1
  
  
  # Iterar sobre cada una de las ventanas definidas
  for (i in seq.int(n.iter)) {
    
    # Definir los rangos a se utilizados para seleccionar las fechas procesables
    # correspondientes a la ventana actual.
    limite.inferior <- (config$params$max.dias.ventana.control * (i - 1)) + 1
    limite.superior <- min(
      config$params$max.dias.ventana.control * i, 
      length(fechas.procesables))
    
    # Seleccionar las fechas procesables correspondientes a la ventana actual.
    fechas.procesables.iter <- fechas.procesables[limite.inferior:limite.superior]

    # Buscar registros pendientes. 
    registros.pendientes <- registro.diario.facade$buscar(
      omm_id = estacion$omm_id,
      estado.registro = "P",
      fecha.desde = min(fechas.procesables.iter),
      fecha.hasta = max(fechas.procesables.iter))
      
    # Reportar iteración actual
    script$info(glue::glue(
      "Iteración {i} de {n.iter}: Se realizará el control",
      " de calidad de {nrow(registros.pendientes)} registros pendientes",
      " de la estación {estacion$nombre} ({estacion$omm_id})."))

    # Si no hay registros pendientes, reportar error y detener ejecución
    if (nrow(registros.pendientes) == 0) {
      # En este punto, siempre se debe poder recuperar
      # registros pendientes de la base de datos. 
      script$error(
        mensaje = glue::glue("No se pudieron recuperar los registros pendientes",
                             " para la {estacion$nombre} ({estacion$omm_id}),",
                             " desde {min(fechas.procesables.iter)}",
                             " hasta {max(fechas.procesables.iter)}."),
        abort.execution = TRUE)
      # Liberar memoria
      rm(estacion)
      rm(fecha.primer.pendiente, fecha.ultimo.pendiente, fechas.procesables)
      rm(registros.historicos, estaciones.vecinas)
      rm(n.iter, limite.inferior, limite.superior, fechas.procesables.iter)
      rm(registros.pendientes)
      base::gc()
    }
  
      
    #### ----------------------------------------------------------------------#
    #### EJECUTAR BATERIA DE TESTS PARA ESTA ESTACION ------
    ####
    
    # Test de Rango Fijo (RF01):
    t <- proc.time()
    resultados.RF01 <- TestRangoFijo01(registros.pendientes = registros.pendientes,
                                       estacion = estacion,
                                       limites = config$params$RF01$lim.rango)
    tiempo.RF01 <- proc.time() - t
    
    # Test de Rango Variable (RV01):
    t <- proc.time()
    resultados.RV01 <- TestRangoVariable01(registros.pendientes = registros.pendientes,
                                           limites = config$params$RV01$lim.rango,
                                           min.dias = config$params$RV01$min.dias,
                                           ancho.ventana = config$params$RV01$ancho.ventana,
                                           min.datos.dia = config$params$RV01$min.datos.dia,
                                           registros.historicos = registros.historicos)
    tiempo.RV01 <- proc.time() - t
    
    # Test de Rango Variable (RV02):
    t <- proc.time()
    resultados.RV02 <- TestRangoVariable02(registros.pendientes = registros.pendientes,
                                           n.desviaciones.estandar = config$params$RV02$n.desviaciones.estandar,
                                           ancho.ventana = config$params$RV02$ancho.ventana,
                                           min.datos.dia = config$params$RV02$min.datos.dia,
                                           registros.historicos = registros.historicos)
    tiempo.RV02 <- proc.time() - t
    
    # Test de Rango Variable (RV03):
    t <- proc.time()
    resultados.RV03 <- TestRangoVariable03(registros.pendientes = registros.pendientes,
                                           n.desviaciones.estandar = config$params$RV03$n.desviaciones.estandar,
                                           ancho.ventana = config$params$RV03$ancho.ventana,
                                           min.datos.dia = config$params$RV03$min.datos.dia,
                                           registros.historicos = registros.historicos)
    tiempo.RV03 <- proc.time() - t
    
    # Test de Rango Variable (RV04):
    t <- proc.time()
    resultados.RV04 <- TestRangoVariable04(registros.pendientes = registros.pendientes,
                                           estacion = estacion)
    tiempo.RV04 <- proc.time() - t
    
    # Test de Rango Variable (RV05):
    t <- proc.time()
    resultados.RV05 <- TestRangoVariable05(registros.pendientes = registros.pendientes,
                                           umbral.dia.lluvioso = config$params$RV05$umbral.dia.lluvioso,
                                           factor.test = config$params$RV05$factor.test,
                                           min.datos.mes = config$params$RV05$min.datos.mes,
                                           registros.historicos = registros.historicos)
    tiempo.RV05 <- proc.time() - t
    
    # Test de Rango Variable (RV06):
    t <- proc.time()
    resultados.RV06 <- TestRangoVariable06(registros.pendientes = registros.pendientes,
                                           umbral.dia.lluvioso = config$params$RV06$umbral.dia.lluvioso,
                                           percentil.precipitacion = config$params$RV06$percentil.precipitacion,
                                           min.prop.valores.positivos = config$params$RV06$min.prop.valores.positivos,
                                           min.datos.mes = config$params$RV06$min.datos.mes,
                                           registros.historicos = registros.historicos)
    tiempo.RV06 <- proc.time() - t
    
    # Test de Rango Variable (RV07):
    t <- proc.time()
    resultados.RV07 <- TestRangoVariable07(registros.pendientes = registros.pendientes,
                                           n.desviaciones.estandar= config$params$RV07$n.desviaciones.estandar,
                                           min.datos.mes = config$params$RV07$min.datos.mes,
                                           registros.historicos = registros.historicos)
    tiempo.RV07 <- proc.time() - t
    
    # Test de Continuidad Temporal (CT01):
    t <- proc.time()
    resultados.CT01 <- TestContinuidadTemporal01(registros.pendientes = registros.pendientes,
                                                 umbral.dia.lluvioso = config$params$CT01$umbral.dia.lluvioso,
                                                 max.repetidos = config$params$CT01$max.repetidos,
                                                 registros.historicos = registros.historicos)
    tiempo.CT01 <- proc.time() - t
    
    # Test de Continuidad Temporal (CT02):
    t <- proc.time()
    resultados.CT02 <- TestContinuidadTemporal02(registros.pendientes = registros.pendientes,
                                                 umbral.dia.lluvioso = config$params$CT02$umbral.dia.lluvioso,
                                                 percentil.sec.larga = config$params$CT02$percentil.sec.larga,
                                                 registros.historicos = registros.historicos)
    tiempo.CT02 <- proc.time() - t
    
    # Test de Continuidad Temporal (CT03):
    t <- proc.time()
    resultados.CT03 <- TestContinuidadTemporal03(registros.pendientes = registros.pendientes,
                                                 percentil.max.salto = config$params$CT03$percentil.max.salto,
                                                 registros.historicos = registros.historicos)
    tiempo.CT03 <- proc.time() - t
    
    # Test de Continuidad Temporal (CT04):
    t <- proc.time()
    resultados.CT04 <- TestContinuidadTemporal04(registros.pendientes = registros.pendientes,
                                                 percentil.max.pico = config$params$CT04$percentil.max.pico,
                                                 registros.historicos = registros.historicos)
    tiempo.CT04 <- proc.time() - t
    
    # Test de Continuidad Temporal (CT05):
    t <- proc.time()
    resultados.CT05 <- TestContinuidadTemporal05(registros.pendientes = registros.pendientes,
                                                 parametros = config$params$CT05$parametros,
                                                 ancho.ventana = config$params$CT05$ancho.ventana,
                                                 registros.completos = registros.historicos)
    tiempo.CT05 <- proc.time() - t
    
    # Test de Continuidad Temporal (CT06):
    t <- proc.time()
    resultados.CT06 <- TestContinuidadTemporal06(estacion = estacion, 
                                                 registros.pendientes = registros.pendientes,
                                                 parametros = config$params$CT06$parametros,
                                                 metodos.calculo = config$params$CT06$metodos.calculo,
                                                 meses.a.agregar = config$params$CT06$meses.a.agregar,
                                                 min.n.datos = config$params$CT06$min.n.datos,
                                                 registros.historicos = registros.historicos)
    tiempo.CT06 <- proc.time() - t
    
    # Test de Consistencia Entre Variables (CEV01):
    t <- proc.time()
    resultados.CEV01 <- TestConsistenciaEntreVariables01(registros.pendientes = registros.pendientes)
    tiempo.CEV01 <- proc.time() - t
    
    # Test de Consistencia Entre Variables (CEV02):
    t <- proc.time()
    resultados.CEV02 <- TestConsistenciaEntreVariables02(registros.pendientes = registros.pendientes,
                                                         percentil.tolerancia = config$params$CEV02$perc.tol.tmed2,
                                                         registros.historicos = registros.historicos)
    tiempo.CEV02 <- proc.time() - t
    
    # Test de Consistencia Entre Variables (CEV03):
    t <- proc.time()
    resultados.CEV03 <- TestConsistenciaEntreVariables03(registros.pendientes = registros.pendientes)
    tiempo.CEV03 <- proc.time() - t
    
    # Test de Consistencia Entre Variables (CEV04):
    t <- proc.time()
    resultados.CEV04 <- TestConsistenciaEntreVariables04(registros.pendientes = registros.pendientes)
    tiempo.CEV04 <- proc.time() - t
    
    # Test de Consistencia Entre Variables (CEV05):
    t <- proc.time()
    resultados.CEV05 <- TestConsistenciaEntreVariables05(registros.pendientes = registros.pendientes)
    tiempo.CEV05 <- proc.time() - t
    
    # Test de Consistencia Entre Variables (CEV06):
    t <- proc.time()
    resultados.CEV06 <- TestConsistenciaEntreVariables06(registros.pendientes = registros.pendientes)
    tiempo.CEV06 <- proc.time() - t
    
    # Test de Consistencia Entre Variables (CEV07):
    t <- proc.time()
    resultados.CEV07 <- TestConsistenciaEntreVariables07(registros.pendientes = registros.pendientes)
    tiempo.CEV07 <- proc.time() - t
    
    # Test de Consistencia Entre Variables (CEV08):
    t <- proc.time()
    resultados.CEV08 <- TestConsistenciaEntreVariables08(registros.pendientes = registros.pendientes)
    tiempo.CEV08 <- proc.time() - t
    
    # Test de Consistencia Entre Variables (CEV09):
    t <- proc.time()
    resultados.CEV09 <- TestConsistenciaEntreVariables09(registros.pendientes = registros.pendientes,
                                                         umbral.dia.lluvioso = config$params$CEV09$umbral.dia.lluvioso)
    tiempo.CEV09 <- proc.time() - t
    
    # Test de Consistencia Entre Variables (CEV10):
    t <- proc.time()
    resultados.CEV10 <- TestConsistenciaEntreVariables10(registros.pendientes = registros.pendientes)
    tiempo.CEV10 <- proc.time() - t
    
    # Test de Consistencia Entre Variables (CEV11):
    t <- proc.time()
    resultados.CEV11 <- TestConsistenciaEntreVariables11(registros.pendientes = registros.pendientes)
    tiempo.CEV11 <- proc.time() - t
    
    
    
    # Test de Consistencia Espacial (CES01)
    t <- proc.time()
    # --- Obtener datos de estaciones vecinas
    registros.est.vecinas <- BuscarDatosEstacionesVecinas(est.vecinas = estaciones.vecinas,
                                                          n.vecinas.consideradas = config$params$CES01$n.vecinos.a.usar, 
                                                          variables.consideradas = config$params$CES01$variables,
                                                          fecha.min.pendientes = min(registros.pendientes$fecha),
                                                          fecha.max.pendientes = max(registros.pendientes$fecha),
                                                          registro.diario.facade = registro.diario.facade,
                                                          acotar.por.cant.dias = config$params$CES01$params.reg.espacial$ancho.ventana %/% 2)
    # --- Realizar test
    resultados.CES01 <- TestConsistenciaEspacial01(estacion = estacion, 
                                                   registros.pendientes = registros.pendientes, 
                                                   registros.estacion = registros.historicos,
                                                   estaciones.vecinas = estaciones.vecinas,
                                                   registros.est.vecinas = registros.est.vecinas,
                                                   n.vecinos = config$params$CES01$n.vecinos.a.usar,
                                                   variables.consideradas = config$params$CES01$variables,
                                                   params.reg.espacial = config$params$CES01$params.reg.espacial)
    tiempo.CES01 <- proc.time() - t
    
    # Test de Consistencia Espacial (CES02)
    t <- proc.time()
    # --- Obtener datos de estaciones vecinas
    registros.est.vecinas <- BuscarDatosEstacionesVecinas(est.vecinas = estaciones.vecinas,
                                                          n.vecinas.consideradas = config$params$CES02$n.vecinos.a.usar, 
                                                          variables.consideradas = config$params$CES02$variables,
                                                          fecha.min.pendientes = min(registros.pendientes$fecha),
                                                          fecha.max.pendientes = max(registros.pendientes$fecha),
                                                          registro.diario.facade = registro.diario.facade,
                                                          acotar.por.cant.meses = 1)
    
    # --- Realizar test
    resultados.CES02 <- TestConsistenciaEspacial02(estacion = estacion, 
                                                   registros.pendientes = registros.pendientes, 
                                                   registros.estacion = registros.historicos,
                                                   estaciones.vecinas = estaciones.vecinas,
                                                   registros.est.vecinas = registros.est.vecinas,
                                                   n.vecinos = config$params$CES02$n.vecinos.a.usar,
                                                   variables.consideradas = config$params$CES02$variables,
                                                   params.reg.espacial = config$params$CES02$params.reg.espacial)
    tiempo.CES02 <- proc.time() - t
    
    # Test de Consistencia Espacial (CES03)
    t <- proc.time()
    # --- Obtener datos de estaciones vecinas
    registros.est.vecinas <- BuscarDatosEstacionesVecinas(est.vecinas = estaciones.vecinas,
                                                          n.vecinas.consideradas = config$params$CES03$n.vecinos.a.usar,
                                                          variables.consideradas = config$params$CES03$variables,
                                                          fecha.min.pendientes = min(registros.pendientes$fecha),
                                                          fecha.max.pendientes = max(registros.pendientes$fecha),
                                                          registro.diario.facade = registro.diario.facade)
    
    # El test solo se puede hacer si hay al menos 3 vecinas con datos!!
    if (length(unique(registros.est.vecinas$omm_id)) >= 3) {
      # --- Realizar test
      resultados.CES03 <- TestConsistenciaEspacial03(estacion = estacion,
                                                     registros.pendientes = registros.pendientes,
                                                     registros.estacion = registros.historicos,
                                                     estaciones.vecinas = estaciones.vecinas,
                                                     registros.est.vecinas = registros.est.vecinas,
                                                     n.vecinos = config$params$CES03$n.vecinos.a.usar,
                                                     variables.consideradas = config$params$CES03$variables,
                                                     params.test = config$params$CES03$params.test)
    } else {
      resultados.CES03 <- registros.pendientes %>%
        dplyr::filter(variable_id %in% config$params$CES03$variables) %>%
        dplyr::select(omm_id, fecha, variable_id) %>%
        dplyr::mutate(pasa_test.CES03 = NA)
    }
    tiempo.CES03 <- proc.time() - t
    
    # Test de Consistencia Espacial (CES04)
    t <- proc.time()
    # --- Obtener datos de estaciones vecinas
    registros.est.vecinas <- BuscarDatosEstacionesVecinas(est.vecinas = estaciones.vecinas,
                                                          n.vecinas.consideradas = config$params$CES04$n.vecinos.a.usar, 
                                                          variables.consideradas = "prcp",
                                                          fecha.min.pendientes = min(registros.pendientes$fecha),
                                                          fecha.max.pendientes = max(registros.pendientes$fecha),
                                                          registro.diario.facade = registro.diario.facade)
    
    
    
    # El test solo se puede hacer si hay al menos 3 vecinas con datos!!
    if (length(unique(registros.est.vecinas$omm_id)) >= 3) {
      # --- Realizar test
      resultados.CES04 <- TestConsistenciaEspacial04(estacion = estacion, 
                                                     registros.pendientes = registros.pendientes, 
                                                     registros.estacion = registros.historicos,
                                                     estaciones.vecinas = estaciones.vecinas,
                                                     registros.est.vecinas = registros.est.vecinas,
                                                     n.vecinos = config$params$CES04$n.vecinos.a.usar, 
                                                     umbral.dia.lluvioso = config$params$CES04$umbral.dia.lluvioso,
                                                     params.test = config$params$CES04$params.test)
    } else {
      resultados.CES04 <- registros.pendientes %>%
        dplyr::filter(variable_id %in% config$params$CES03$variables) %>%
        dplyr::select(omm_id, fecha, variable_id) %>%
        dplyr::mutate(pasa_test.CES04 = NA)
    }
    tiempo.CES04 <- proc.time() - t
    
    # Test de Consistencia Espacial (CES05)
    t <- proc.time()
    # --- Busqueda de estaciones vecinas a la central (la estación central es la que se está analizando)
    estaciones.vecinas <- estacion.facade$buscarVecinas(omm_id = dplyr::pull(estacion, omm_id), 
                                                        max.distancia = config$params$CES05$params.vecinos$max.distancia,
                                                        max.dif.elevacion = config$params$CES05$params.vecinos$max.dif.elevacion, 
                                                        exhaustivo = TRUE) 
    # --- Obtener datos de estaciones vecinas
    registros.est.vecinas <- BuscarDatosEstacionesVecinas(est.vecinas = estaciones.vecinas,
                                                          variables.consideradas = config$params$CES05$variables,
                                                          fecha.min.pendientes = min(registros.pendientes$fecha),
                                                          fecha.max.pendientes = max(registros.pendientes$fecha),
                                                          registro.diario.facade = registro.diario.facade,
                                                          acotar.a.pendientes = TRUE)  
    
    # --- Obtener estadísticas precalculadas
    estadisticas.precalculadas <- estadistico.facade$buscarEstadisticasDiferenciasPrediccionEspacial(
      omm_id = dplyr::pull(estacion, omm_id),
      estadistico = c('Q50', 'MAD'))
    
    # --- Realizar test
    resultados.CES05 <- TestConsistenciaEspacial05(estacion = estacion,
                                                   registros.pendientes = registros.pendientes,
                                                   estaciones.vecinas = estaciones.vecinas,
                                                   registros.est.vecinas = registros.est.vecinas,
                                                   variables.consideradas = config$params$CES05$variables,
                                                   min.estaciones.prediccion = config$params$CES05$min.estaciones.prediccion,
                                                   sist.ref.coordenadas = config$params$CES05$sist.ref.coordenadas,
                                                   factor.mad = config$params$CES05$factor.mad,
                                                   estadisticas = estadisticas.precalculadas)
    tiempo.CES05 <- proc.time() - t
    
    
    #### ----------------------------------------------------------------------#
    #### PRODUCIR DICTAMENES ----
    ####
    
    # Obtener dictamen general para cada fecha y variable en base a resultados 
    #   de los tests. Arrancar siempre con registros pendientes!!
    resultados.estacion <- registros.pendientes %>%
      # como el resultado debe tener solo las siguientes columnas:
      # (omm_id, fecha, variable_id, valor, pasa_test.*, dictamen)
      # estado y num_observaciones están demás
      dplyr::select(-estado, -num_observaciones) %>% 
      # se agrega una columna para cada test
      dplyr::left_join(resultados.RF01, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.RV01, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.RV02, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.RV03, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.RV04, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.RV05, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.RV06, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.RV07, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CT01, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CT02, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CT03, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CT04, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CT05, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CT06, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CEV01, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CEV02, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CEV03, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CEV04, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CEV05, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CEV06, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CEV07, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CEV08, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CEV09, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CEV10, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CEV11, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CES01, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CES02, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CES03, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CES04, by = c("omm_id", "fecha", "variable_id")) %>%
      dplyr::left_join(resultados.CES05, by = c("omm_id", "fecha", "variable_id")) %>%
      # finalmente se agrega una columna para el dictamen y se genera el dictamen
      dplyr::mutate(dictamen = GenerarDictamenRegistroVariable(
        variable_id, valor,
        pasa_test.RF01, 
        pasa_test.RV01, pasa_test.RV02, pasa_test.RV03, 
        pasa_test.RV04, pasa_test.RV05, pasa_test.RV06, 
        pasa_test.RV07,
        pasa_test.CT01, pasa_test.CT02, pasa_test.CT03, 
        pasa_test.CT04, pasa_test.CT05, pasa_test.CT06,
        pasa_test.CEV01, pasa_test.CEV02, pasa_test.CEV03,
        pasa_test.CEV04, pasa_test.CEV05, pasa_test.CEV06,
        pasa_test.CEV07, pasa_test.CEV08, pasa_test.CEV09,
        pasa_test.CEV10, pasa_test.CEV11,
        pasa_test.CES01, pasa_test.CES02, pasa_test.CES03,
        pasa_test.CES04, pasa_test.CES05))
    
    #### ----------------------------------------------------------------------#
    #### ALMACENAR RESULTADOS EN LA BASE DE DATOS ----
    ####
    
    # Poner como VERIFICADOS los registros procesados.
    # Actualizar estados de variables de dichos registros de acuerdo a los 
    #   dictamenes producidos.
    # Insertar resultados de todos los tests para cada fecha y variable 
    #   analizada.
    script$info(glue::glue(
      "Almacenando resultados de control de calidad para la estación",
      " {estacion$nombre} ({estacion$omm_id})"))
    registro.diario.facade$actualizarEstacion(
      omm_id = estacion$omm_id,
      registros.pendientes = resultados.estacion,
      fecha.control = script$getStartTime())
    
    #### ----------------------------------------------------------------------#
    #### LIMPIAR MEMORIA (variables creadas al iterar ventanas) -----
    ####
    
    rm(limite.inferior, limite.superior, fechas.procesables.iter)
    rm(registros.pendientes)
    rm(registros.est.vecinas, estadisticas.precalculadas)
    rm(resultados.RF01, 
       resultados.RV01, resultados.RV02, resultados.RV03, resultados.RV04,
       resultados.RV05, resultados.RV06, resultados.RV07,
       resultados.CT01, resultados.CT02, resultados.CT03, resultados.CT04,
       resultados.CT05, resultados.CT06,
       resultados.CEV01, resultados.CEV02, resultados.CEV03, resultados.CEV04, 
       resultados.CEV05, resultados.CEV06, resultados.CEV07, resultados.CEV08, 
       resultados.CEV09, resultados.CEV10, resultados.CEV11, 
       resultados.CES01, resultados.CES02, resultados.CES03, resultados.CES04, 
       resultados.CES05,
       resultados.estacion)
    base::gc()
    #### -----------------------------------------------------------------------

  } # Fin de la iteración sobre ventanas
  
  #### ----------------------------------------------------------------------#
  #### LIMPIAR MEMORIA (variables creadas antes de iterar ventanas) -----
  ####
  
  rm(estacion)
  rm(fecha.primer.pendiente, fecha.ultimo.pendiente)
  rm(registros.historicos, estaciones.vecinas)
  rm(fechas.procesables, n.iter)
  base::gc()
  #### -----------------------------------------------------------------------
  
  return (NULL)
}

# ------------------------------------------------------------------------------
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#

