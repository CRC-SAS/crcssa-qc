
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- Tests de Control de Calidad para datos de Estaciones Convencionales
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#




# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- GRUPO 5 DE TESTS -- TESTS DE CONSISTENCIA ESPACIAL (CES)
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#


# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Espacial 01 (CES01) ----

# --- Este test se basa en la utilizacion de valores de una variable (ej., tmax)
# --- observados en un numero de estaciones "vecinas" para calcular (a) un valor ajustado
# --- para la estacion central (o sea, la que se esta analizando) y (b) una estimacion
# --- de la variabilidad de esa estimacion. Estos valores se estiman para la posicion central
# --- de una ventana movil con una cierta extension temporal (por ej., 91 dias).
# --- Por ejemplo, se usan datos para los dias 1 a 91 en el registro historico para estimar
# --- un valor y una dispersion que se usan para comparar con el valor del dia 46 - centro
# --- de la ventana temporal - en la estacion central.
# --- Si el valor en la estacion central cae fuera del intervalo definido con las 
# --- estimaciones mencionadas arriba, se identifica a ese valor como "extremo" o "sospechoso".
# --- Este test corresponde al "spatial regression test" (SRT) desarrollado por K. Hubbard
# --- y descrito en:
# --- Hubbard et al 2005, "Performance of Quality Assurance Procedures for an Applied
# --- Climate Information System", Journal of Atmospheric and Oceanic Technology 22,
# --- pages 105-112.

# --- OBS:
# --- Para este test no es suficiente usar los registros históricos (registros anteriores 
# --- al primer pendiente) y los registros pendientes de la estación. Por la ventana que
# --- maneja el test, es necesario usar todos los registros de la estación analizada, la 
# --- idea es que siempre haya al menos ventana/2 días más, tanto antes como despues de 
# --- los registros pendientes. Lo que implica la utilización de datos del CRC para los 
# --- cuales aún se permiten modificaciones!!

TestConsistenciaEspacial01 <- function(estacion, registros.pendientes, registros.estacion, 
                                       estaciones.vecinas, registros.est.vecinas, n.vecinos,
                                       variables.consideradas, params.reg.espacial) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(estacion) || is.null(registros.pendientes) || is.null(registros.estacion) ||
      is.null(estaciones.vecinas) || is.null(registros.est.vecinas) || is.null(n.vecinos) ||
      is.null(variables.consideradas) || is.null(params.reg.espacial)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CES01 = logical())
  
  
  # Se seleccionan solo los registros pendientes asociados a las variables a ser analizadas
  registros.pendientes %<>% dplyr::filter(variable_id %in% variables.consideradas)
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Se calcula la fecha mínima que permite completar la ventana para el primer y el último día pendiente
  n.dias.compl.ventana = abs(params.reg.espacial$ancho.ventana %/% 2)
  fecha.ini.primer.ventana = min(registros.pendientes$fecha) - lubridate::days(n.dias.compl.ventana)
  fecha.fin.ultima.ventana = max(registros.pendientes$fecha) + lubridate::days(n.dias.compl.ventana)

  # Si no hay suficientes días en registros.estacion, no se puede seguir
  if (min(registros.estacion$fecha) > fecha.ini.primer.ventana) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}),",
      " Test de Consistencia Espacial 01 -- No hay datos suficientes",
      " para completar la ventana cuyo día central es el primer día",
      " en los registros pendientes!"))
    if (nrow(registros.pendientes) < params.reg.espacial$ancho.ventana) return(empty_result)
  }
  if (max(registros.estacion$fecha) < fecha.fin.ultima.ventana) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}),",
      " Test de Consistencia Espacial 01 -- No hay datos suficientes",
      " para completar la ventana cuyo día central es el último día",
      " en los registros pendientes!"))
    if (nrow(registros.pendientes) < params.reg.espacial$ancho.ventana) return(empty_result)
  }
  
  # Se seleccionan los registros de estaciones vecinas a ser utilizadas
  registros.est.vecinas %<>% dplyr::filter(variable_id %in% variables.consideradas)

  # Si no hay datos de estaciones vecinas, no se puede seguir
  if (nrow(registros.est.vecinas) == 0) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}), Test de Consistencia",
      " Espacial 01 -- No hay datos para estaciones vecinas!!"))
    return(empty_result)
  }
  
  resultado.CES01 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test (las variables indicadas en el archivo de parametrizacion)
    .x = variables.consideradas,
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      
      # Se preparan los datos para que tengan el formato requerido por la
      # función RealizarRegresionesEspaciales, que es la que realiza regresiones 
      # para datos entre la estacion central y cada estacion vecina.
      
      # El formato resultante es un dataframe cuyas columnas son las estaciones y están ordenadas de la
      # siguiente manera: la primer columna es la estación central, las siguientes llevan el nombre de vecx
      # donde x representa el orden de importancia de la estación vecina.
      
      # Esta preparación se debe hacer por variable porque en registros.est.vecinas puede haber más vecinas 
      # que las indicadas en el archivo de configuración. Esto se debe a que al obtener los datos de las 
      # estaciones vecinas se verifica, por variable, si la estación tiene datos o no, si no tiene datos no 
      # se la incluye, por lo tanto puede que una estación se incluya para una variable y no para otra!!
      
      datos.para.regresion <- PrepararDatosParaRegresion(estacion = estacion, 
                                                         registros.pendientes.estacion = registros.pendientes, 
                                                         otros.registros.de.la.estacion = registros.estacion, 
                                                         estaciones.vecinas = estaciones.vecinas, 
                                                         registros.estaciones.vecinas = registros.est.vecinas, 
                                                         n.vecinas.a.considerar = n.vecinos, 
                                                         variables.a.considerar = variable_analizada) %>% 
        tidyr::complete(fecha = base::seq.Date(min(fecha), max(fecha), by = "days")) %>%
        dplyr::select(fecha, variable_id, central, dplyr::starts_with("vec"))
      
      # --- Seleccionar los datos a ser utilizados
      datos.var.analizada <- datos.para.regresion %>%
        # Se van a utilizar solo los registros asociados a la variable analizada
        dplyr::filter(variable_id == variable_analizada) %>% dplyr::select(-variable_id) %>%
        # Se utiliza la cantidad mínima de registros que permiten completar las ventanas
        # Se debe poder completar la ventana inicial (centrada en el primer día pendiente)
        # y también la ventana final (centrada en el último día pendiente)
        dplyr::filter(fecha >= fecha.ini.primer.ventana & fecha <= fecha.fin.ultima.ventana) 
      
      # --- En algunas estaciones, puede que no haya datos para ningún vecino, en ese caso no se puede hacer el test
      if (length(datos.var.analizada %>% dplyr::select(dplyr::starts_with("vec")) %>% colnames()) == 0)
        return (registros.pendientes %>%
                  dplyr::filter(variable_id == variable_analizada) %>%
                  dplyr::mutate(pasa_test.CES01 = NA) %>%
                  dplyr::select(omm_id, fecha, variable_id, pasa_test.CES01))
      
      # --- Llamar a funcion que realiza tests de regresion espacial con estaciones vecinas.
      # --- La funcion se corre para ventanas temporales de ancho definido arriba.
      
      t <- proc.time()
      resultados.espaciales <- datos.var.analizada %>%
        dplyr::mutate( re_es = 
                         zoo::rollapply(data = ., 
                                        by.column = FALSE,
                                        width = params.reg.espacial$ancho.ventana,
                                        FUN = RealizarRegresionesEspaciales,
                                        reg.esp.min.datos = params.reg.espacial$min.n.datos,
                                        reg.esp.min.vecinos = params.reg.espacial$min.n.vecinos,
                                        reg.esp.min.corr = params.reg.espacial$min.corr,
                                        by = 1,
                                        align = "center",
                                        fill = NA) %>%
                         # se transforma la salida (de tipo matrix) a una lista iterable por purrr::map
                         # porque purrr, por el momento, no soporta matrices, ver: 
                         # https://github.com/tidyverse/purrr/issues/341#issuecomment-362950447
                         { if ( length(dim(.)) == 2 )
                           # Esto falla si zoo::rollapply no retorna una matriz.
                           purrr::array_tree(2) %>% purrr::transpose() %>% 
                           # se selecciona x.prima y s.prima (por pos), y se hace un cast a double
                           purrr::map(~ .x[3:4]) %>% purrr::map(~ purrr::modify(.x, as.double)) %>%
                           # se agrega nombres a la lista
                           purrr::map(~ purrr::set_names(.x, c("x.prima", "s.prima")))
                         else
                           list(list(x.prima = NA, s.prima = NA))
                         }
        ) %>% tidyr::unnest_wider(re_es)  # se tranforma la list en re_es en columnas
      t2 <- proc.time() - t
      
      
      # --- Ahora que tenemos estimaciones de x.prima y s.prima para cada ventana temporal,
      # --- definimos un factor (factor.regr.espacial) que multiplica a s.prima y
      # --- aseguramos que los datos para la estacion central esten dentro de un intervalo
      # --- definido por (x.prima - factor * s.prima) <= valor.central <= (x.prima + factor * s.prima),
      # --- (ver ecuacion 5 en Hubbard et al. 2005).
      
      factor.regr.espacial <- params.reg.espacial$factor.regr.esp
      
      # Aquí se evalua el test,
      registros.variable <- registros.pendientes %>%
        dplyr::filter(variable_id == variable_analizada) %>%
        dplyr::left_join(resultados.espaciales, by = "fecha") %>%
        dplyr::mutate(lim.inf = x.prima - (factor.regr.espacial * s.prima)) %>%
        dplyr::mutate(lim.sup = x.prima + (factor.regr.espacial * s.prima)) %>%
        dplyr::mutate(pasa_test.CES01 = !(central <= lim.inf | central >= lim.sup)) %>%
        dplyr::select(omm_id, fecha, variable_id, pasa_test.CES01)
      
      return(registros.variable)
    })
  
  return(resultado.CES01)
  
} # Fin de TestConsistenciaEspacial01()

# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Espacial 02 (CES02) ----

# --- Este test se basa en la utilizacion de valores de una variable (ej., tmax)
# --- observados en un numero de estaciones "vecinas" para calcular diferencias
# --- entre el valor de una variable (ej., tmax) para la estacion central
# --- (o sea, la que se esta analizando) y un valor para la estacion central
# --- estimado a partir de estaciones vecinas.
# --- Este test esta BASADO en el test de regresion espacial descrito en:
# --- Durre et al., 2010, "Comprehensive Automated Quality Assurance of
# --- Daily Surface Observations", J. of Applied Meteorology and Climatology 49: 1615-1633.
# --- El test tiene algunas diferencias con respecto al metodo desarrollado por Hubbard
# --- (e implementado en la funcion RealizarRegresionesEspaciales() ) que se utiliza
# --- en el test 01 de consistencia espacial.
# --- Para una discusion de las diferencias, ver articulo de Durre et al. 2010,
# --- seccion 6.a, pagina 1624.

# --- MODIFICACION: El test original de Durre et al. utiliza umbrales fijos para residuos
# --- y residuos estandarizados. Aqui se calculan percentiles que se usan para definir
# --- limites de los valores aceptados.

# --- OBS:
# --- Para este test no es suficiente usar los registros históricos (registros anteriores 
# --- al primer pendiente) y los registros pendientes de la estación. Como el análisis se 
# --- realiza por mes/año +/- 15 días (15 días anteriores y posteriores a cada mes) es 
# --- necesario agregar a los pendientes un mes al principio y un mes al final!!

TestConsistenciaEspacial02 <- function(estacion, registros.pendientes, registros.estacion, 
                                       estaciones.vecinas, registros.est.vecinas, n.vecinos,
                                       variables.consideradas, params.reg.espacial) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(estacion) || is.null(registros.pendientes) || is.null(registros.estacion) ||
      is.null(estaciones.vecinas) || is.null(registros.est.vecinas) || is.null(n.vecinos) ||
      is.null(variables.consideradas) || is.null(params.reg.espacial)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CES02 = logical())
  
  
  # Se seleccionan solo los registros pendientes asociados a las variables a ser analizadas
  registros.pendientes %<>% dplyr::filter(variable_id %in% variables.consideradas)
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  
  # --- Se calcula las fechas mínima y máxima necesarias para la realización del test
  # --- La fecha inferior es el primer día del mes anterior al primer pendiente
  fecha.min <- lubridate::floor_date(min(registros.pendientes$fecha), unit="month") %m-% base::months(1)
  # --- La fecha superior es el último día del mes posterior al ultimo pendiente
  fecha.max <- lubridate::ceiling_date(max(registros.pendientes$fecha), unit="month") %m+% base::months(1) - lubridate::days(1)
  # --- Resumiendo, para correr el test se agrega un mes previo y un mes posterior a los pendientes!!
  # --- Este mes se debe descartar del análisis de los pendientes porque podrían no ser correctos!!
  
  # Si no hay registros complementarios para la estación central, no se puede seguir
  if (min(registros.estacion$fecha) > fecha.min ) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}),",
      " Test de Consistencia Espacial 02 -- Se requiere, como mínimo,",
      " un mes de datos previos al mes del primer pendiente!"))
    if (nrow(registros.pendientes) < 31) return(empty_result) # el test requiere 15 dias previos y posteriores (una ventana de 31 días)
  }
  
  # Si no hay registros complementarios para la estación central, no se puede seguir
  if (max(registros.estacion$fecha) < fecha.max ) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}),",
      " Test de Consistencia Espacial 02 -- Se requiere, como mínimo,",
      " un mes de datos posteriores al mes del último pendiente!"))
    if (nrow(registros.pendientes) < 31) return(empty_result) # el test requiere 15 dias previos y posteriores (una ventana de 31 días)
  }
  
  # Se seleccionan los registros de estaciones vecinas a ser utilizadas
  registros.est.vecinas %<>% dplyr::filter(variable_id %in% variables.consideradas)
  
  # Si no hay datos de estaciones vecinas, no se puede seguir
  if (nrow(registros.est.vecinas) == 0) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}), Test de Consistencia",
      " Espacial 02 -- No hay datos para estaciones vecinas!!"))
    return(empty_result)
  }
  
  resultado.CES02 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test (las variables indicadas en el archivo de parametrizacion)
    .x = variables.consideradas,
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      
      # Se preparan los datos para que tengan el formato requerido por la
      # función RealizarRegresionesEspaciales2, que es la que realiza regresiones 
      # para datos entre la estacion central y cada estacion vecina.
      
      # El formato resultante es un dataframe cuyas columnas son las estaciones y están ordenadas de la
      # siguiente manera: la primer columna es la estación central, las siguientes llevan el nombre de vecx
      # donde x representa el orden de importancia de la estación vecina.
      
      # Esta preparación se debe hacer por variable porque en registros.est.vecinas puede haber más vecinas 
      # que las indicadas en el archivo de configuración. Esto se debe a que al obtener los datos de las 
      # estaciones vecinas se verifica, por variable, si la estación tiene datos o no, si no tiene datos no 
      # se la incluye, por lo tanto puede que una estación se incluya para una variable y no para otra!!
      
      datos.para.regresion <- PrepararDatosParaRegresion(estacion = estacion, 
                                                         registros.pendientes.estacion = registros.pendientes, 
                                                         otros.registros.de.la.estacion = registros.estacion, 
                                                         estaciones.vecinas = estaciones.vecinas, 
                                                         registros.estaciones.vecinas = registros.est.vecinas, 
                                                         n.vecinas.a.considerar = n.vecinos, 
                                                         variables.a.considerar = variable_analizada) %>% 
        tidyr::complete(fecha = base::seq.Date(min(fecha), max(fecha), by = "days")) %>%
        dplyr::select(fecha, variable_id, central, dplyr::starts_with("vec"))
      
      # --- Seleccionar los datos a ser utilizados
      datos.var.analizada <- datos.para.regresion %>%
        # Se van a utilizar solo los registros asociados a la variable analizada
        dplyr::filter(variable_id == variable_analizada) %>% dplyr::select(-variable_id) 
      
      # --- En algunas estaciones, puede que no haya datos para ningún vecino, en ese caso no se puede hacer el test
      if (length(datos.var.analizada %>% dplyr::select(dplyr::starts_with("vec")) %>% colnames()) == 0)
        return (registros.pendientes %>%
                  dplyr::filter(variable_id == variable_analizada) %>%
                  dplyr::mutate(pasa_test.CES02 = NA) %>%
                  dplyr::select(omm_id, fecha, variable_id, pasa_test.CES02))
     
      
      # --- Este paso produce estimaciones de las diferencias entre el valor en la estacion
      # --- central y el valor estimado a partir de estaciones vecinas. Estas estimaciones
      # --- se expresan tanto (a) en residuos en las unidades de la variable analizada
      # --- (ej., grados C para tenperatura maxima) como (b) en residuos estandarizados,
      # --- calculados a partir de la media y la desviacion estandard de residuos dentro de cada
      # --- ventana temporal analizada.
      # --- Para mas detalles sobre este paso, ver codigo de funcion RealizarRegresionesEspaciales2()
      
      
      # --- Serie debe ser de tipo zoo
      serie <- datos.var.analizada %>%
        dplyr::filter(fecha >= fecha.min & fecha <= fecha.max) %>%
        zoo::read.zoo(format="%Y-%m-%d")
      
      # --- Producir una serie con los valores mas cercanos a la estacion central
      # --- para cada vecina usando una ventana de +/- 1 dia (3 dias en total).
      serie.aproximada <- datos.var.analizada %>%
        dplyr::filter(fecha >= fecha.min & fecha <= fecha.max) %>%
        zoo::read.zoo(format="%Y-%m-%d") %>%
        AproximarSerieOriginal() 
      
      
      resultados.espaciales <- RealizarRegresionesEspaciales2(serie = serie,
                                                              serie.aproximada = serie.aproximada,
                                                              reg.esp.min.pares = params.reg.espacial$min.n.pares,
                                                              reg.esp.min.vecinos = params.reg.espacial$min.n.vecinos,
                                                              reg.esp.max.vecinos = params.reg.espacial$max.n.vecinos,
                                                              reg.esp.min.corr = params.reg.espacial$min.corr) %>% 
        zoo::fortify.zoo() %>% dplyr::rename(fecha = Index) # Tranformar el resultado obtenido a tibble
      
      # --- En el manuscrito de Durre et al. (2010) se usa un valor fijo para identificar extremos.
      # --- En ese caso si (a) el valor absoluto del residuo es > 8 grados C Y
      # --- (b) el valor absoluto del residuo estandarizado es > 4 unidades,
      # --- entonces se identifica a un registro como extremo.
      # ---
      # --- MODIFICACION: En este caso vamos a usar percentiles para definir los limites
      # --- de los intervalos fuera de los cuales un valor se considera extremo.
      # --- Por ejemplo, usamos los percentiles 0.01 y 0.99 como limites tanto para
      # --- los residuos absolutos como estandarizados
      
      # --- Definir umbrales para identificar residuos extremos en terminos de percentiles.
      limites <- resultados.espaciales %>%
        dplyr::mutate(lim.resids = stats::quantile(resid, 
                                                   probs = params.reg.espacial$perc.lim.resid, 
                                                   na.rm = TRUE)) %>%
        dplyr::mutate(lim.std.resids = stats::quantile(std.resid, 
                                                       probs = params.reg.espacial$perc.lim.std.resid, 
                                                       na.rm = TRUE)) 
      
      # --- Realizar el test para identificar residuos extremos.
      # --- El test tiene valor TRUE para los residuos que NO son extremos.
      registros.variable <- registros.pendientes %>%
        dplyr::filter(variable_id == variable_analizada) %>%
        dplyr::left_join(limites, by = "fecha") %>%
        # --- Realizar tests para residuos y residuos estandarizados
        # --- El test pasa si el valor cae dentro del intervalo calculado con estaciones vecinas
        dplyr::mutate(pasa_test.CES02 = !(resid > lim.resids & std.resid > lim.std.resids)) %>%
        dplyr::select(omm_id, fecha, variable_id, pasa_test.CES02)
      
      return(registros.variable)
    })
  
  return(resultado.CES02)
  
} # Fin de TestConsistenciaEspacial02()

# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Espacial 03 (CES03) ----

# --- El test se basa en el calculo de anomalias con respecto a las medias para
# --- cada dia del anio.
# --- La anomalia para un dia de la estacion central se compara con anomalias para
# --- estaciones vecinas, usando datos para tres dias (i-1, i y i+1) centrados en la fecha
# --- del valor central.
# --- Si la anomalia para el valor central difiere de TODAS las anomalias en
# --- estaciones vecinas por mas de un umbral determinado DELTA
# --- (ej., Durre et al. usan 10 grados C),
# --- entonces el test falla (es decir, las anomalias vecinas NO CORROBORAN el valor en
# --- las estacion central).
# --- Este test esta BASADO en el test de corroboracion espacial descrito en:
# --- Durre et al., 2010, "Comprehensive Automated Quality Assurance of
# --- Daily Surface Observations", J. of Applied Meteorology and Climatology 49: 1615-1633.

# --- OBS:
# --- Para este test no es suficiente usar los registros históricos (registros anteriores 
# --- al primer pendiente) y los registros pendientes de la estación. Como en el test es
# --- necesario calcular la media biweight para cada dia del año, es necesario utilizar 
# --- todos los datos existentes para cada una de las estaciones analizadas por el test!!

TestConsistenciaEspacial03 <- function(estacion, registros.pendientes, registros.estacion, 
                                       estaciones.vecinas, registros.est.vecinas, n.vecinos,
                                       variables.consideradas, params.test) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(estacion) || is.null(registros.pendientes) || is.null(registros.estacion) ||
      is.null(estaciones.vecinas) || is.null(registros.est.vecinas) || is.null(n.vecinos) ||
      is.null(variables.consideradas) || is.null(params.test)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CES03 = logical())
  
  
  # Se seleccionan solo los registros pendientes asociados a las variables a ser analizadas
  registros.pendientes %<>% dplyr::filter(variable_id %in% variables.consideradas)
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Si no hay registros complementarios para la estación central, no se puede seguir
  if (nrow(registros.estacion) == 0) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}), Test de Consistencia",
      " Espacial 03 -- No hay datos para la estación central!!"))
    return(empty_result)
  }
  
  # Se seleccionan los registros de estaciones vecinas a ser utilizadas
  registros.est.vecinas %<>% dplyr::filter(variable_id %in% variables.consideradas)
  
  # Si no hay datos de estaciones vecinas, no se puede seguir
  if (nrow(registros.est.vecinas) == 0) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}), Test de Consistencia",
      " Espacial 03 -- No hay datos para estaciones vecinas!!"))
    return(empty_result)
  }
  
  resultado.CES03 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test (las variables indicadas en el archivo de parametrizacion)
    .x = variables.consideradas,
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      
      # Se preparan los datos para que tengan el formato requerido para el test de corroboracion 
      # espacial para temperaturas de Durre et al. (2010)
      
      # El formato resultante es un dataframe cuyas columnas son las estaciones y están ordenadas de la
      # siguiente manera: la primer columna es la estación central, las siguientes llevan el nombre de vecx
      # donde x representa el orden de importancia de la estación vecina.
      
      # Esta preparación se debe hacer por variable porque en registros.est.vecinas puede haber más vecinas 
      # que las indicadas en el archivo de configuración. Esto se debe a que al obtener los datos de las 
      # estaciones vecinas se verifica, por variable, si la estación tiene datos o no, si no tiene datos no 
      # se la incluye, por lo tanto puede que una estación se incluya para una variable y no para otra!!
      
      datos.para.regresion <- PrepararDatosParaRegresion(estacion = estacion, 
                                                         registros.pendientes.estacion = registros.pendientes, 
                                                         otros.registros.de.la.estacion = registros.estacion, 
                                                         estaciones.vecinas = estaciones.vecinas, 
                                                         registros.estaciones.vecinas = registros.est.vecinas, 
                                                         n.vecinas.a.considerar = n.vecinos, 
                                                         variables.a.considerar = variable_analizada) %>% 
        tidyr::complete(fecha = base::seq.Date(min(fecha), max(fecha), by = "days")) %>%
        dplyr::select(fecha, variable_id, central, dplyr::starts_with("vec"))
      
      # --- Seleccionar los datos a ser utilizados
      datos.var.analizada <- datos.para.regresion %>%
        # Se van a utilizar solo los registros asociados a la variable analizada
        dplyr::filter(variable_id == variable_analizada) %>% dplyr::select(-variable_id) 
      
      # --- En algunas estaciones, puede que no haya datos para ningún vecino, en ese caso no se puede hacer el test
      if (length(datos.var.analizada %>% dplyr::select(dplyr::starts_with("vec")) %>% colnames()) == 0)
        return (registros.pendientes %>%
                  dplyr::filter(variable_id == variable_analizada) %>%
                  dplyr::mutate(pasa_test.CES03 = NA) %>%
                  dplyr::select(omm_id, fecha, variable_id, pasa_test.CES03))
      
      # --- El test de corroboracion espacial para temperaturas de Durre et al. (2010)
      # --- se basa en anomalias con respecto a una media calculada para cada dia del anio
      # --- usando una ventana temporal de un ancho determinado.
      # --- NOTA: Durre et al. usan una ventana temporal de 15 dias.
      
      # --- Primero se calcula para cada estacion (la central y las vecinas con datos)
      # --- una media resistente para cada dia del anio, es decir, 365 filas!
      
      t1 <- proc.time()
      media.bw.dia.anio <- datos.var.analizada %>% dplyr::select(-fecha) %>%
        purrr::imap_dfc(
          fechas = dplyr::pull(datos.var.analizada, fecha),
          .f = function(valores, columna, fechas) {
            # --- Calculamos estadisticas de tendencia central y dispersion para cada dia del anio.
            # --- Las estadisticas se calculan usando una ventana temporal de ancho a especificar
            # --- centrada en cada dia del anio.
            media.c = CalcularEstadisticasDescriptivas(fechas = fechas, valores = valores,
                                                       ancho.ventana = params.test$vent.calc.estadisticas,
                                                       min.cantidad.datos = 10, agrupar.por = "dia")
            if (columna == "central") {
              return(media.c %>% dplyr::select(mes_dia, !!columna := media_biweight))
            } else {
              return(media.c %>% dplyr::select(!!columna := media_biweight))
            }
          })
      t2 <- proc.time() - t1 # +/- 11 segundos
      
      # --- Luego de calcular la media para cada día del año ya no es necesario
      # --- trabajar con tantos datos, es suficiente con pendientes +/- ventana
      datos.reducidos <- datos.var.analizada %>% dplyr::filter(
        fecha > min(registros.pendientes$fecha) - lubridate::days(params.test$ancho.ventana.corr) & 
          fecha < max(registros.pendientes$fecha) + lubridate::days(params.test$ancho.ventana.corr) )
      
      # --- Se asigna a cada fecha en datos.var.analizada, su correpondiente media resistente
      media.bw <- datos.reducidos %>% dplyr::select(fecha) %>%
        dplyr::mutate(mes_dia = CalcularMesDia(fecha)) %>%
        dplyr::left_join(media.bw.dia.anio, by = "mes_dia") %>%
        dplyr::select(-mes_dia)
      
      # --- Calcular anomalias usando las observaciones para esta estacion y las medias
      # --- biweight estimadas para cada dia del anio.
      
      anomalias <- datos.reducidos %>% dplyr::select(-fecha) %>%
        purrr::map2_df(dplyr::select(media.bw, -fecha), ~ .x - .y) %>%
        dplyr::mutate(fecha = datos.reducidos$fecha) %>%
        dplyr::select(fecha, dplyr::everything())
      
      
      # --- Comparar anomalias en la estacion central y en cada estacion vecina.
      # --- Se usa una ventana temporal de ancho IMPAR para facilitar la determinacion
      # --- de la posicion central de la ventana.
      # --- En Durre et al. (2010) se usa una ventana de 3 dias.
      # --- El ancho de la ventana se especifica en el archivo de configuracion.
      
      ancho.ventana <- params.test$ancho.ventana.corr # Ancho de la ventana temporal
      
      # --- Definir parametros para test de corroboracion espacial.
      # --- Se definen:
      # --- (1) cual es el numero minimo de anomalias para vecinos para realizar el test
      # --- de corroboracion, y
      # --- (2) la diferencia maxima tolerada entre la anomalia  central y TODAS
      # --- las anomalias para vecinos (si la diferencia es mayor que esta, el test falla).
      
      min.numero.anoms.vecinos <- params.test$min.anoms
      delta <- params.test$delta
      
      # --- Llamar a funcion que realiza tests de corroboracion espacial con estaciones vecinas.
      # --- La funcion se corre para ventanas temporales de ancho definido arriba.
      
      pasa_test.CES03 <- anomalias %>% 
        dplyr::mutate(pasa_test = dplyr::select(., -fecha) %>%
                        zoo::rollapply(by.column = FALSE,
                                       width = ancho.ventana,
                                       FUN = RealizarCorroboracionEspacial,
                                       min.numero.anoms.vecinos = min.numero.anoms.vecinos,
                                       delta = delta,
                                       by = 1,
                                       align = "center",
                                       fill = NA))
      
      
      # --- Se asocian los pendientes con los resultados obtenidos antes
      registros.variable <- registros.pendientes %>%
        dplyr::filter(variable_id == variable_analizada) %>%
        dplyr::left_join(pasa_test.CES03, by = "fecha") %>%
        dplyr::select(omm_id, fecha, variable_id, pasa_test.CES03 = pasa_test)
      
      return(registros.variable)
    })
  
  return(resultado.CES03)
  
} # Fin de TestConsistenciaEspacial03()

# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Espacial 04 (CES04) para prcp (precipitacion total diaria) ----

# --- El test se basa en el calculo de anomalias con respecto a las medias para cada dia del anio.
# --- La anomalia para un dia de la estacion central se compara con anomalias para
# --- estaciones vecinas, usando datos para tres dias (i-1, i y i+1) centrados en la fecha
# --- del valor central.
# --- Si la anomalia para el valor central difiere de TODAS las anomalias en estaciones vecinas
# --- por mas de un umbral determinado DELTA (ej., Durre et al. usan 10 grados C),
# --- entonces el test falla (es decir, las anomalias vecinas NO CORROBORAN el valor en
# --- las estacion central).
# --- Este test esta BASADO en el test de corroboracion espacial descrito en:
# --- Durre et al., 2010, "Comprehensive Automated Quality Assurance of
# --- Daily Surface Observations", J. of Applied Meteorology and Climatology 49: 1615-1633.

TestConsistenciaEspacial04 <- function(estacion, registros.pendientes, registros.estacion, 
                                       estaciones.vecinas, registros.est.vecinas, n.vecinos, 
                                       umbral.dia.lluvioso, params.test) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(estacion) || is.null(registros.pendientes) || is.null(registros.estacion) ||
      is.null(estaciones.vecinas) || is.null(registros.est.vecinas) || is.null(n.vecinos) || 
      is.null(umbral.dia.lluvioso) || is.null(params.test)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CES04 = logical())
  
  
  # Se seleccionan solo los registros pendientes asociados a las variables a ser analizadas
  registros.pendientes %<>% dplyr::filter(variable_id == 'prcp')
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Si no hay registros complementarios para la estación central, no se puede seguir
  if (nrow(registros.estacion) == 0) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}), Test de Consistencia",
      " Espacial 04 -- No hay datos para la estación central!!"))
    return(empty_result)
  }
  
  # Se seleccionan los registros de estaciones vecinas a ser utilizadas
  registros.est.vecinas %<>% dplyr::filter(variable_id == 'prcp')
  
  # Si no hay datos de estaciones vecinas, no se puede seguir
  if (nrow(registros.est.vecinas) == 0) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}), Test de Consistencia",
      " Espacial 04 -- No hay datos para estaciones vecinas!!"))
    return(empty_result)
  }
  
  # Se preparan los datos para que tengan el formato requerido por la
  # función CalcularRankingParaDiaDelAnio, además, para que el calculo del rankig 
  # sea correcto, se modifican a NA toda precipitación menor al umbra.prcp 
  # definido en el archivo de configuración
  
  # El formato resultante es un dataframe cuyas columnas son las estaciones y están ordenadas de la
  # siguiente manera: la primer columna es la estación central, las siguientes llevan el nombre de vecx
  # donde x representa el orden de importancia de la estación vecina.
  
  # Esta preparación se debe hacer por variable porque en registros.est.vecinas puede haber más vecinas 
  # que las indicadas en el archivo de configuración. Esto se debe a que al obtener los datos de las 
  # estaciones vecinas se verifica, por variable, si la estación tiene datos o no, si no tiene datos no 
  # se la incluye, por lo tanto puede que una estación se incluya para una variable y no para otra!!
  
  datos.var.analizada <- PrepararDatosParaRegresion(estacion = estacion, 
                                                    registros.pendientes.estacion = registros.pendientes, 
                                                    otros.registros.de.la.estacion = registros.estacion, 
                                                    estaciones.vecinas = estaciones.vecinas, 
                                                    registros.estaciones.vecinas = registros.est.vecinas, 
                                                    n.vecinas.a.considerar = n.vecinos, 
                                                    variables.a.considerar = "prcp") %>%
    purrr::modify_if(is.numeric, ~ ifelse(.x > umbral.dia.lluvioso, .x, NA)) %>% 
    tidyr::complete(fecha = base::seq.Date(min(fecha), max(fecha), by = "days")) %>%
    dplyr::select(fecha, central, dplyr::starts_with("vec"))
  
  # --- En algunas estaciones, puede que no haya datos para ningún vecino, en ese caso no se puede hacer el test
  if (length(datos.var.analizada %>% dplyr::select(dplyr::starts_with("vec")) %>% colnames()) == 0)
    return (registros.pendientes %>%
              dplyr::filter(variable_id == "prcp") %>%
              dplyr::mutate(pasa_test.CES04 = NA) %>%
              dplyr::select(omm_id, fecha, variable_id, pasa_test.CES04))
  
  # --- Calcular rankings de valores de lluvia para cada estacion (central y vecinas).
  # --- Para cada dia del anio, se calcula un ranking de los valores de lluvia > 0.1 mm
  # --- dentro de una ventana de 29 dias centrada en el dia siendo analizado.
  # --- Los rankings se expresan en porcentaje del valor maximo de lluvia
  # --- observado dentro de la ventana.
  # --- Si no hay por lo menos 20 valores > 0.1mm dentro de la ventana, los rankings
  # --- se llenan con NA.
  
  t1 <- proc.time()
  ranking.dia.anio <- datos.var.analizada %>% dplyr::select(-fecha) %>%
    purrr::imap_dfc(
      fechas = dplyr::pull(datos.var.analizada, fecha),
      .f = function(valores, columna, fechas) {
        # --- min.cantidad.datos = 20,
        # --- Hay mas de 20 días con valores de lluvia en la ventana? (requerido por Durre et al. 2010)
        ranking <- CalcularRankingParaDiaDelAnio(fechas = fechas, valores = valores,
                                                 ancho.ventana = params.test$ancho.ventana.ranking, 
                                                 min.cantidad.datos = 20)
        if (columna == "central") {
          return(ranking %>% dplyr::select(fecha, !!columna := ranking))
        } else {
          return(ranking %>% dplyr::select(!!columna := ranking))
        }
      })
  t2 <- proc.time() - t1 # +/- 10 segundos
      
  # --- Ahora se calcula una cantidad llamada
  # --- ‘minimum absolute target–neighbor difference’ o "matd" para valores de lluvias
  # --- en una estacion central y centro de una ventana de 3 dias. 
  # --- Ver Durre et al. (2010).
  
  matd.lluvias <- datos.var.analizada %>% 
    dplyr::mutate(matd.lluvia = 
                    dplyr::select(., -fecha) %>%
                    zoo::rollapply(by.column = FALSE,
                                   width = params.test$ancho.ventana.matd,
                                   FUN = CalcularMatd,
                                   by = 1,
                                   align = "center",
                                   fill = NA,
                                   min.numero.datos.vecinos = params.test$min.datos.vecinos)) %>%
    dplyr::select(fecha, matd.lluvia) 
  
  # --- Tambien se calcula el matd pero usando los rankings de lluvia.
  # --- Los rankings se calculan con la funcion CalcularRankingParaDiaAnio().
  
  matd.rankings <- ranking.dia.anio %>% 
    dplyr::mutate(matd.ranking = 
                    dplyr::select(., -fecha) %>%
                    zoo::rollapply(by.column = FALSE,
                                   width = params.test$ancho.ventana.matd,
                                   FUN = CalcularMatd,
                                   by = 1,
                                   align = "center",
                                   fill = NA,
                                   min.numero.datos.vecinos = params.test$min.datos.vecinos)) %>%
    dplyr::mutate(matd.ranking = ifelse(matd.ranking == 0, NA, matd.ranking)) %>%
    dplyr::select(fecha, matd.ranking)
  
  # --- Si se puede calcular un valor de matd.rankings, se calcula un umbral
  # --- de precipitacion usando la formula que se muestra mas abajo
  # --- (Ecuacion C1 en Durre et al. 2010, pagina 1631).
  # --- Si no se puede calcular matd.rankings,
  # --- se le asigna al umbral un valor de 269.24 mm (ver explicacion en Durre et al. 2010).
  # --- OBS: en lugar de 269.24 mm nosotros usamos 180 mm
  
  umbrales <- matd.rankings %>%
    # Ecuacion C1 en Durre et al. 2010
    dplyr::mutate(umbral = round((-45.72 * log(matd.ranking)) + 180, 1)) %>%
    dplyr::mutate(umbral = ifelse(!is.na(umbral), umbral, 180)) # TODO Chequear esto
  
  # --- Realizar el test de corroboracion espacial.
  # --- Finalmente se comparan los matd para lluvias con el umbral calculado.
  # --- Si matd.lluvia > umbral, el test falla.
  resultado.CES04 <- registros.pendientes %>%
    dplyr::filter(variable_id == "prcp") %>%
    dplyr::left_join(matd.lluvias, by = "fecha") %>%
    dplyr::left_join(umbrales, by = "fecha") %>%
    dplyr::mutate(pasa_test.CES04 = matd.lluvia <= umbral) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CES04)
  
  return(resultado.CES04)
  
} # Fin de TestConsistenciaEspacial04()

# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Espacial 05 (CES05) ----

# --- 

TestConsistenciaEspacial05 <- function(estacion, registros.pendientes,
                                       estaciones.vecinas, registros.est.vecinas,
                                       variables.consideradas, min.estaciones.prediccion,
                                       sist.ref.coordenadas, factor.mad, estadisticas) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(estacion) || is.null(registros.pendientes) || 
      is.null(estaciones.vecinas) || is.null(registros.est.vecinas) ||
      is.null(variables.consideradas) || is.null(min.estaciones.prediccion) || 
      is.null(sist.ref.coordenadas) || is.null(factor.mad) || is.null(estadisticas)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                 variable_id = character(), pasa_test.CES05 = logical())
  
  
  # Se seleccionan solo los registros pendientes asociados a las variables a ser analizadas
  registros.pendientes %<>% dplyr::filter(variable_id %in% variables.consideradas)
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Si no hay suficientes estaciones vecinas, no se puede seguir
  if (nrow(estaciones.vecinas) < min.estaciones.prediccion) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}), Test de Consistencia",
      " Espacial 05 -- No hay suficientes estaciones vecinas!!"))
    return(empty_result)
  }
  
  # Se seleccionan los registros de estaciones vecinas a ser utilizadas
  fechas.en.pendientes <- registros.pendientes %>% dplyr::pull(fecha) %>% base::unique()
  registros.est.vecinas %<>% dplyr::filter(fecha %in% fechas.en.pendientes & variable_id %in% variables.consideradas)
    
  # Si no hay datos de estaciones vecinas, no se puede seguir
  if (nrow(registros.est.vecinas) == 0) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}), Test de Consistencia"),
      " Espacial 05 -- No hay datos para estaciones vecinas!!")
    return(empty_result)
  }
  
  # Se seleccionan los estadisticos que van a ser utilizados
  meses.en.pendientes <- registros.pendientes %>% dplyr::pull(fecha) %>% lubridate::month() %>% base::unique()
  estadisticas %<>% dplyr::filter(mes %in% meses.en.pendientes & variable_id %in% variables.consideradas)
  
  # Si no hay estadisticas, no se puede seguir
  if (nrow(estadisticas) == 0) {
    futile.logger::flog.warn(glue::glue(
      "Estación {estacion$nombre} ({estacion$omm_id}), Test de Consistencia"),
      " Espacial 05 -- No hay estadisticas precalculadas para los meses y variables pendientes!!")
    return(empty_result)
  }
  
  # Se seleccionan las columnas necesarias y se las renombra
  estacion.central <- estacion %>%
    dplyr::rename(latitud = lat_dec, longitud = lon_dec, elevacion = elev) %>%
    dplyr::select(omm_id, nombre, latitud, longitud, elevacion, nivel_adm1, nivel_adm2)
  
  # Se seleccionan las columnas necesarias y se las renombra
  estaciones.vecinas <- estaciones.vecinas %>%
    dplyr::rename(latitud = lat_dec, longitud = lon_dec, elevacion = elev) %>%
    dplyr::select(omm_id, nombre, latitud, longitud, elevacion, nivel_adm1, nivel_adm2, distancia, diferencia_elevacion)
  
  # Crear SF de estaciones (central y vecinas) y pasarlos a sistema de coordenadas UTM 20S
  estaciones <- estaciones.vecinas %>%
    dplyr::select(-distancia, -diferencia_elevacion) %>%
    dplyr::bind_rows(estacion.central) %>%
    sf::st_as_sf(coords = c('longitud', 'latitud'), crs = sist.ref.coordenadas$proj4string$latlon) %>%
    sf::st_transform(crs = sist.ref.coordenadas$proj4string$utm)
  
  # Registros diarios
  registros.diarios <- dplyr::bind_rows(
    registros.pendientes %>% 
      dplyr::filter(variable_id %in% variables.consideradas) %>% 
      dplyr::select(omm_id, fecha, variable_id, valor),
    registros.est.vecinas %>% 
      dplyr::filter(variable_id %in% variables.consideradas) %>% 
      dplyr::select(omm_id, fecha, variable_id, valor)
    )
  
  
  # Se interpolan los datos
  omm_central_id  <- dplyr::pull(estacion.central, omm_id)
  conf.prediccion <- list(min_estaciones_prediccion = min.estaciones.prediccion)
  predicciones    <- PredecirValores(estaciones = estaciones, 
                                     registros.diarios = registros.diarios, 
                                     omm_central_id = omm_central_id, 
                                     config = conf.prediccion)
  
  
  # Si no se interpoló nada, no se puede seguir
  if (is.null(predicciones) || (nrow(predicciones) == 0)) return (empty_result)
  
  
  # Calcular diferencias respecto al valor observado
  dif.prediccion.observados <- registros.pendientes %>% 
    dplyr::filter(variable_id %in% variables.consideradas) %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::rename(valor_observado = valor) %>%
    dplyr::left_join(predicciones, by = c("omm_id", "fecha", "variable_id")) %>%
    dplyr::mutate(diferencia_prediccion = valor_prediccion - valor_observado)
  
  
  # Preparar estadisticas para el análisis, pasar a formato ancho y renombrar columnas
  estadisticas.ancho <- estadisticas %>% 
    dplyr::filter(variable_id %in% variables.consideradas) %>%
    tidyr::spread(estadistico, valor) %>%
    dplyr::rename(mediana.precalculada = Q50, mad.precalculado = MAD)
  
  
  # --- Realizar el test de corroboracion espacial.
  resultado.CES05 <- registros.pendientes %>% 
    dplyr::filter(variable_id %in% variables.consideradas) %>% 
    dplyr::left_join(dif.prediccion.observados, by = c("omm_id", "fecha", "variable_id")) %>%
    dplyr::mutate(mes = lubridate::month(fecha)) %>%
    dplyr::left_join(estadisticas.ancho, by = c("omm_id", "mes", "variable_id")) %>%
    dplyr::mutate(lim.inf = mediana.precalculada - (factor.mad * mad.precalculado)) %>%
    dplyr::mutate(lim.sup = mediana.precalculada + (factor.mad * mad.precalculado)) %>%
    dplyr::mutate(pasa_test.CES05 = diferencia_prediccion >= lim.inf & diferencia_prediccion <= lim.sup) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CES05)
    
  
  return(resultado.CES05)
  
} # Fin de TestConsistenciaEspacial05()

# ------------------------------------------------------------------------------

