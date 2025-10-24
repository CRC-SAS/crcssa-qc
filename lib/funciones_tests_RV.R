
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- Tests de Control de Calidad para datos de Estaciones Convencionales
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#




# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- GRUPO 2 DE TESTS -- TESTS DE RANGO VARIABLE (RV) ----
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#


# -----------------------------------------------------------------------------#
# --- Definicion de Test de Rango Variable 01 (RV01) ----

# --- Este test identifica residuos "extremos" respecto a un
# --- ciclo estacional ajustado para la variable considerada.
# --- Como umbrales para identificar residuos extremos 
# --- se definen dos percentiles límites (uno inferior y uno superior),
# --- por ejemplo 0.01 (o sea el percentil 1%) y 0.99 (percentil 99%).
# --- Los percentiles extremos son calculados (a) mes por mes o (b) con todos los datos.
# --- Residuos menores que el percentil inferior o mayores que el percentil superior
# --- son considerados extremos.

TestRangoVariable01 <- function(registros.pendientes, limites, min.dias, 
                                ancho.ventana, min.datos.dia, registros.historicos) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) || is.null(limites) || is.null(min.dias) ||
      is.null(ancho.ventana) || is.null(min.datos.dia) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.RV01 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  resultado.RV01 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test (las variables indicadas en el archivo de parametrizacion)
    .x = base::intersect(names(limites),unique(registros.pendientes$variable_id)),
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      limites.variable <- limites[[variable_analizada]]
      
      # De los registros historicos, se toman solo aquellos asociados a la variable analizada
      datos.hist <- registros.historicos %>% 
        dplyr::filter(variable_id == variable_analizada) %>%
        dplyr::select(omm_id, fecha, variable_id, valor) 
      
      # Si no hay datos para seguir el analisis se retorna solo las columnas
      if (length(datos.hist$valor[!is.na(datos.hist$valor)]) < min.dias) return(empty_result)
      
      # --- Llamar función para desestacionalizar la variable analizada
      hist.desest <- AjustarCicloEstacional(datos.hist, return.tibble = TRUE)  
      
      # Calcular estadísticas diarias
      # --- Calcular el limite inferior y el limite superior para los residuos
      estadisticas <- CalcularEstadisticasDescriptivas(fechas = dplyr::pull(hist.desest, fecha),
                                                       valores = dplyr::pull(hist.desest, residuo), 
                                                       ancho.ventana = ancho.ventana, 
                                                       min.cantidad.datos = min.datos.dia,
                                                       agrupar.por = "dia",
                                                       perc.inf = limites.variable$lim.inf,
                                                       perc.sup = limites.variable$lim.sup)
      # Seleccionar estadisticos a ser utilizados
      estadisticas <- estadisticas %>% dplyr::select(mes_dia, ext_inf, ext_sup)
      
      # De los registros pendientes, se toman solo aquellos asociados a la variable analizada 
      datos.pend <- registros.pendientes %>% 
        dplyr::filter(variable_id == variable_analizada) %>%
        dplyr::select(omm_id, fecha, variable_id, valor) 
      
      # Se recalcula el ciclo estacional y los residuos para la union de datos.hist y datos.pend
      # (este recalculo solo tiene sentido cuando se hacen test automáticos con datos pendientes 
      # ficticios, ya que para los tests automatizados no se usan pendientes obtenidos de la BD)
      pend.desest <- AjustarCicloEstacional(SmartBind(datos.pend, datos.hist, "valor"), return.tibble = TRUE)
      
      # Aquí se evalua el test,
      registros.variable <- datos.pend %>%
        dplyr::left_join(pend.desest, by = "fecha") %>%
        dplyr::mutate(mes_dia = CalcularMesDia(fecha)) %>%
        dplyr::left_join(estadisticas, by = "mes_dia") %>%
        # se evalua el valor analizado y se agrega una variable 
        # booleana que indica si el test fue superado o no
        dplyr::mutate(pasa_test.RV01 = (residuo >= ext_inf) & (residuo <= ext_sup)) %>%
        dplyr::select(omm_id, fecha, variable_id, pasa_test.RV01)
      
      return(registros.variable)
      
    })
  
  return (resultado.RV01)
}  # Fin de funcion TestRangoVariable01()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Rango Variable 02 (RV02) ----

# --- Este test identifica residuos "extremos" respecto a medianas y 
# --- "seudo" desvíos estandard, estimados para cada día del año.
# --- El seudo desvío estandar se estima a partir del rango intercuartil (RIC),
# --- que es la diferencia entre el percentil 75 y el percentil 25.
# --- El seudo desvío estandar se estima como RIC / 1.349.
# --- Si los datos tienen una distribución normal (gaussiana), el desvío estandard
# --- de la distribución es el rango intercuartil / 1.349.
# --- Las medianas, rangos intercuartiles y seudo desvíos estandard se calculan
# --- usando ventanas temporales de 3 y 5 días alrededor del día de interés.

TestRangoVariable02 <- function(registros.pendientes, n.desviaciones.estandar,
                                ancho.ventana, min.datos.dia, registros.historicos) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) || is.null(n.desviaciones.estandar) ||
      is.null(ancho.ventana) || is.null(min.datos.dia) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.RV02 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  resultado.RV02 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test (las variables indicadas en el archivo de parametrizacion)
    .x = base::intersect(names(n.desviaciones.estandar),unique(registros.pendientes$variable_id)),
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      
      # De los registros historicos, se toman solo aquellos asociados a la variable analizada
      datos.hist <- registros.historicos %>% dplyr::filter(variable_id == variable_analizada) 
      
      # Si no hay datos para seguir el analisis se retorna solo las columnas
      if (nrow(datos.hist) == 0) return(empty_result)
      
      # Calcular estadísticas diarias
      # --- Calcular mediana y rango intercuartil
      # --- para cada día del año, usando ventanas temporales de 3 y 5 días
      # --- (o sea, 1 y 2 días a cada lado del día del año siendo analizado).
      # --- calcular "seudo" desviación estandar (SDS) como rango intercuartil / 1.349.
      estadisticas <- CalcularEstadisticasDescriptivas(fechas = dplyr::pull(datos.hist, fecha), 
                                                       valores = dplyr::pull(datos.hist, valor), 
                                                       ancho.ventana = ancho.ventana,
                                                       min.cantidad.datos = min.datos.dia,
                                                       agrupar.por = "dia")
      # Seleccionar estadisticos a ser utilizados
      estadisticas <- estadisticas %>% dplyr::select(mes_dia, mediana, pseudo_desviacion_estandar)
      
      # Se obtiene, del archivo de parametrizacion, el numero de desviaciones estandar
      # que permite identificar "sospechosos" para la varibale analizada
      min.N.sd  <- n.desviaciones.estandar[[variable_analizada]] 
      
      # Aquí se evalua el test,
      registros.variable <- registros.pendientes %>%
        dplyr::filter(variable_id == variable_analizada) %>%
        dplyr::mutate(mes_dia = CalcularMesDia(fecha)) %>%
        dplyr::left_join(estadisticas, by = "mes_dia") %>%
        # Calcular los scores Z para cada valor observado usando resultados de biweight.
        # Ver Ecuacion 5, pagina 858 en Feng, S., Q. Hu & W. Qian. 2004.
        # "Quality control of meteorological data in China 1951-2000: A new dataset",
        # International Journal of Climatology 24: 853-870. DOI: 10.1002/joc.1047 
        # OBS: no usamos media y SD biweight, sino mediana y Pseudo-desviacion estándar (IQR / 1.349)
        dplyr::mutate(z = abs(valor - mediana) / pseudo_desviacion_estandar) %>%
        # se evalua el valor analizado y se agrega una variable 
        # booleana que indica si el test fue superado o no
        dplyr::mutate(pasa_test.RV02 = (z <= min.N.sd)) %>%
        # dplyr::mutate(pasa_test.RV02=( round(abs(valor-mediana)/pseudo_desviacion_estandar,3) <= min.N.sd)) %>%
        dplyr::select(omm_id, fecha, variable_id, pasa_test.RV02)
      
      return(registros.variable)
      
    })
  
  return (resultado.RV02)
}  # Fin de funcion TestRangoVariable02()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Rango Variable 03 (RV03) ----

# --- Este test identifica residuos "extremos" respecto a medias y 
# --- desviaciones estandard resistentes, estimadas para cada día del año.
# --- La media y desviación estandar se estiman usando un procedimiento resistente
# --- a valores extremos (funcion biweight) usando ventanas temporales 
# --- de 3 o 5 días alrededor del día de interés.
# --- Por ejemplo la media y desvío estandar biweight correspondientes al 5 de enero
# --- se calculan con los valores para el 4, 5 y 6 de enero de todos los años disponibles.
# --- Una vez que se han estimado las medias y desvíos estandar usando biweight,
# --- se calculan los scores Z para cada valor observado. El score Z se calcula como:
# --- Z(dia i) = abs((valor(dia i) - media_bw (dia i)) / desvio estandar bw (dia i)).
# --- Al usar el valor absoluto de Z, se define un umbral único para identificar
# --- valores extremos (ej., Z > 5), que incluye grandes desvíos
# --- tanto positivos como negativos.

TestRangoVariable03 <- function(registros.pendientes, n.desviaciones.estandar,
                                ancho.ventana, min.datos.dia, registros.historicos) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) || is.null(n.desviaciones.estandar) ||
      is.null(ancho.ventana) || is.null(min.datos.dia) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.RV03 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  resultado.RV03 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test (las variables indicadas en el archivo de parametrizacion)
    .x = base::intersect(names(n.desviaciones.estandar),unique(registros.pendientes$variable_id)),
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      
      # De los registros historicos, se toman solo aquellos asociados a la variable analizada
      datos.hist <- registros.historicos %>% dplyr::filter(variable_id == variable_analizada) 
      
      # Si no hay datos para seguir el analisis se retorna solo las columnas
      if (nrow(datos.hist) == 0) return(empty_result)
      
      # Caluclar estadísticas diarias		
      # --- Calcular media y desviacion standard robusta (usando funcion biweight)
      # --- para cada dia del año, usando ventanas temporales de 3 y 5 días
      # --- ( o sea, 1 y 2 días a cada lado del día del año siendo analizado).
      # --- El argumento "cc" controla la distancia calculada desde el centro a partir
      # --- de la cual los valores tienen un peso de 0. Se recomienda usar un valor entre 6 y 9.
      # --- Para una distribucion Gaussiana, valores de c = 6 (9) asignan peso cero a
      # --- valores ubicados a mas de 4 (6) desvios estandar respecto a la media.  
      # --- Ver Lanzante (1996).
      estadisticas <- CalcularEstadisticasDescriptivas(fechas = dplyr::pull(datos.hist, fecha), 
                                                       valores = dplyr::pull(datos.hist, valor), 
                                                       ancho.ventana = ancho.ventana,
                                                       min.cantidad.datos = min.datos.dia,
                                                       agrupar.por = "dia")
      # Seleccionar estadisticos a ser utilizados
      estadisticas <- estadisticas %>% dplyr::select(mes_dia, media_biweight, desviacion_estandar_biweight)
      
      # Se obtiene, del archivo de parametrizacion, el numero de desviaciones estandar
      # que permite identificar "sospechosos" para la varibale analizada
      min.N.sd  <- n.desviaciones.estandar[[variable_analizada]] 
      
      # Aquí se evalua el test,
      registros.variable <- registros.pendientes %>%
        dplyr::filter(variable_id == variable_analizada) %>%
        dplyr::mutate(mes_dia = CalcularMesDia(fecha)) %>%
        dplyr::left_join(estadisticas, by = "mes_dia") %>%
        # Calcular los scores Z para cada valor observado usando resultados de biweight.
        # Ver Ecuacion 5, pagina 858 en Feng, S., Q. Hu & W. Qian. 2004.
        # "Quality control of meteorological data in China 1951-2000: A new dataset",
        # International Journal of Climatology 24: 853-870. DOI: 10.1002/joc.1047 
        dplyr::mutate(z = abs(valor - media_biweight) / desviacion_estandar_biweight) %>%
        # se evalua el valor analizado y se agrega una variable 
        # booleana que indica si el test fue superado o no
        dplyr::mutate(pasa_test.RV03 = (z <= min.N.sd)) %>%
        # dplyr::mutate(pasa_test.RV03=( round(abs(valor-media_biweight)/desviacion_estandar_biweight,3) <= min.N.sd)) %>%
        dplyr::select(omm_id, fecha, variable_id, pasa_test.RV03)
      
      return(registros.variable)
      
    })
  
  return (resultado.RV03)
}  # Fin de funcion TestRangoVariable03()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Rango Variable 04 (RV04) ----

# --- En este test no se ajusta un ciclo estacional, sino que se usa
# --- el largo máximo del día (calculado con la latitud y día del año)
# --- como límite superior para valores de heliofanía. El límite inferior
# --- es 0.

TestRangoVariable04 <- function(registros.pendientes, estacion) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) || is.null(estacion)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.RV04 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # --- Calcular el largo del día dada una latitud y día del año (1-366).
  
  library(insol)
  
  # --- Primero calculamos el largo del día usando función daylength en paquete "insol"  
  # --- Referencia: Corripio, J. G.: 2003, Vectorial algebra algorithms for calculating terrain
  # --- parameters from DEMs and the position of the sun for solar radiation modelling
  # --- in mountainous terrain. 
  # --- International Journal of Geographical Information Science 17(1), 1-23.
  
  largo.dia <- registros.pendientes %>% 
    dplyr::filter(variable_id == "helio") %>%
    dplyr::mutate(largo_dia = insol::daylength(lat = estacion$lat_dec,
                                               lon = estacion$lon_dec,
                                               jd = insol::JD(as.POSIXct(fecha)),
                                               tmz = -3)[, "daylen"]) %>%
    dplyr::select(fecha, largo_dia)
  
  # --- Fin calculo del largo del dia para cada fecha pendiente
  
  detach("package:insol", unload=TRUE)
  
  # --- Si hay pendientes sigo, sino retorno solo las columnas
  # --- si no hubiera pendientes nrow(largo.dia) seria 0
  if (nrow(largo.dia) == 0) return(empty_result)
  
  # --- Verifico si el valor medido esta entre 0 y las horas
  # --- de sol calculadas en el paso previo con el paquete insol
  resultado.RV04 <- registros.pendientes %>%
    dplyr::filter(variable_id == "helio") %>%
    dplyr::left_join(largo.dia, by = "fecha") %>%
    # --- Realizar el test para identificar valores de heliofanía que exceden
    # --- la duración máxima del día.Se agrega un 5% a la duración máxima del día
    # --- en caso de que se redondee para arriba el valor en los datos.
    dplyr::mutate(pasa_test.RV04 = (valor >= 0) & (valor <= (largo_dia * 1.05))) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.RV04)
  
  return(resultado.RV04)
  
}  # Fin de funcion TestRangoVariable04()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Rango Variable 05 (RV05) - SOLO PARA PRECIPITACION ----

# --- Este test identifica residuos "extremos" respecto a un umbral
# --- de precipitación total diaria estimado para cada MES del año.
# --- Para calcular el umbral para cada mes, se usan valores diarios de lluvia > 0.1 mm.
# --- Con estos valores se calculan (a) el percentil 75 y (b) el rango intercuartil
# --- de totales de precipitación (> 0.001 mm) para cada mes.
# --- El umbral es: umbral(mes i) = percentil75(mes i) + (factor * rango intercuartil(mes i)).
# --- El factor que multiplica al rango intercuartil puede ser 3 o 5.
# --- Ejemplos de uso de factor 3:
# ---   Trenberth & Paolino 1980;
# ---   Peterson et al. 1998;
# ---   Gonzalez-Rouco 1981
# --- Ejemplos de uso de factor 5: Climdex Extra QC

TestRangoVariable05 <- function(registros.pendientes, umbral.dia.lluvioso, 
                                factor.test, min.datos.mes, registros.historicos) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) || is.null(umbral.dia.lluvioso) ||
      is.null(factor.test) || is.null(min.datos.mes) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.RV05 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # De los registros historicos, se toman solo aquellos asociados a la variable analizada
  # pero además, solo los dias lluviosos (aquellos con totales diarios > un umbral, ej., 0.1 mm)
  datos.hist <- registros.historicos %>% 
    dplyr::filter(variable_id == "prcp") %>% 
    dplyr::filter(valor > umbral.dia.lluvioso) 
  
  # Si no hay datos para seguir el analisis se retorna solo las columnas
  if (nrow(datos.hist) == 0) return(empty_result)
  
  # Caluclar estadísticas mensuales
  estadisticas <- CalcularEstadisticasDescriptivas(fechas = dplyr::pull(datos.hist, fecha), 
                                                   valores = dplyr::pull(datos.hist, valor), 
                                                   min.cantidad.datos = min.datos.mes,
                                                   agrupar.por = "mes")
  
  estadisticas <- estadisticas %>%
    dplyr::mutate(umbral = p75 + (factor.test * rango_intercuartil)) %>%
    dplyr::select(mes_num, umbral)
  
  # --- Realizar el test que identifica precipitaciones diarias extremas
  resultado.RV05 <- registros.pendientes %>%
    dplyr::filter(variable_id == "prcp") %>%
    dplyr::mutate(mes_num = lubridate::month(fecha)) %>%
    dplyr::left_join(estadisticas, by = "mes_num") %>%
    # --- Verifico si el valor medido es <= al umbral
    dplyr::mutate(pasa_test.RV05 = (valor <= umbral)) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.RV05)
  
  return(resultado.RV05)
  
}  # Fin de funcion TestRangoVariable05()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Rango Variable 06 (RV06) - SOLO PARA PRECIPITACION ----

# --- Este test está basado en el ajuste - para cada mes - de una distribución gamma
# --- a los valores de precipitación diaria.

# --- Ver Seccion 6.1 de capitulo de Hubbard et al. (2012).
# --- Hubbard, K., You, J. and Shulski, M., 2012.
# --- Toward a Better Quality Control of Weather Data.
# --- In: M.S.F. Nezhad (Editor), Practical Concepts of Quality Control. InTech.
# --- http://www.intechopen.com/books/practical-concepts-of-quality-control/toward-a-better-quality-control-of-weather-data

TestRangoVariable06 <- function(registros.pendientes, umbral.dia.lluvioso, 
                                percentil.precipitacion, min.prop.valores.positivos, 
                                min.datos.mes, registros.historicos) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) || is.null(umbral.dia.lluvioso) || 
      is.null(percentil.precipitacion) || is.null(min.prop.valores.positivos) || 
      is.null(min.datos.mes) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.RV06 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # De los registros historicos, se toman solo aquellos asociados a la variable analizada
  # pero además, solo los dias lluviosos (aquellos con totales diarios > un umbral, ej., 0.1 mm)
  datos.hist <- registros.historicos %>% 
    dplyr::filter(variable_id == "prcp") %>% 
    # no voy a seleccionar los valores mayores al umbral.dia.lluvioso
    # sino que voy a modificar los datos, los menores al umbral.dia.lluvioso van a ser 0
    dplyr::mutate(valor = replace(valor, valor <= umbral.dia.lluvioso, 0)) %>%
    dplyr::mutate(mes_num = lubridate::month(fecha))
  
  # Si no hay datos para seguir el analisis se retorna solo las columnas
  if (nrow(datos.hist) == 0) return(empty_result)
  
  # aplicar AjustarParametrosGamma para obtener ajuste para cada mes
  ajuste.gamma <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test (las variables indicadas en el archivo de parametrizacion)
    .x = seq(12),
    # Se define funcion que se aplica a cada variable
    .f = function(mes) { 
      # --- Obtener lluvias históricas del mes 
      prcp.hist.mes <- datos.hist %>% dplyr::filter(mes_num == mes)
      
      # --- Verificar si la cantidad de datos es suficiente para 
      # --- ajustar una distribucion gamma, si no es suficiente,
      # --- entonces retorno solo las columnas
      if (nrow(prcp.hist.mes) < min.datos.mes) 
        return(tibble::tibble(mes_num = mes, umbral.precipitacion = NA))
      
      # --- Verificar que haya al menos un valor de prcp distinto de NA.
      # --- Si todos los valores de prcp son NA, no se puede continuar.
      if (all(is.na(dplyr::pull(prcp.hist.mes, valor))))
        return(tibble::tibble(mes_num = mes, umbral.precipitacion = NA))
      
      # --- Ajustar parametros de distribucion gamma para cada mes
      # --- NOTA: Aca se usa estimacion por maximum likelihood.
      # --- 1ero se calcula los parametros de la gamma
      param.gamma.mes <- base::suppressWarnings(
        AjustarMaximaVerosimilitudGamma(dplyr::pull(prcp.hist.mes, valor), 
                                        numero.muestras = NULL,
                                        min.tasa.valores.positivos = min.prop.valores.positivos))
      
      # --- Si algún parametro de la gamma es NA, no hace falta continuar con el test
      if (any(is.na(param.gamma.mes)))
        return (tibble::tibble(mes_num = mes, umbral.precipitacion = NA))
      
      # --- Verificar si la distribución de valores está bien representado por una gamma
      
      # Realizar test de bondad de ajuste de distribucion gamma.
      # El test se realiza con los valores sin ceros.
      valores_ajustados <- dplyr::pull(prcp.hist.mes, valor)
      valores_aj_sin_ceros <- valores_ajustados[which(valores_ajustados > 0)]  
      # The Kolmogorov-Smirnov (such as ks.test) is only valid as a goodness-of-fit test when the population
      # parameters are known. This is typically not the case in practice. This invalidation occurs
      # because estimating the parameters changes the null distribution of the test statistic; i.e., using the
      # sample to estimate population parameters brings the Kolmogorov-Smirnov test statistic D closer
      # to the null distribution than it would be under the hypothesis where the population parameters are
      # known. In other words, it is biased and results in increased Type II error rates. Lilliefors (1967, 1969) 
      # provided a solution, using Monte Carlo simulation to approximate the shape of the null distribution
      # when the sample statistics are used to estimate population parameters, and to use this null
      # distribution as the basis for critical values. The function LcKS generalizes this solution for a range
      # of continuous distributions.
      KSc.pval.ajuste.gamma <- NA
      if (!rlang::is_empty(valores_aj_sin_ceros)) {
        KSc.ajuste.gamma <- KScorrect::LcKS(valores_aj_sin_ceros, cdf = "pgamma", nreps = 4999, G = 1:9, 
                                            varModel = c("E", "V"), parallel = TRUE, cores = 2)
        KSc.pval.ajuste.gamma <- KSc.ajuste.gamma$p.value  # Extraer P-valor
      }
      
      # --- Despues calculo el ajuste gamma, esto retorna el umbral en mm
      # --- Si el test de bondad del ajuste de la gamma pasa (pval >= 0.1), 
      # --- entonces se calcula el umbral de precipitación, sino es NA 
      umbral.precipitacion.mes <- NA
      if (!is.na(KSc.pval.ajuste.gamma) && KSc.pval.ajuste.gamma >= 0.1)
        umbral.precipitacion.mes <- stats::qgamma(p = percentil.precipitacion, 
                                                  shape = param.gamma.mes$alpha, 
                                                  scale = param.gamma.mes$beta)
      
      # --- Guardo los resultados en un tibble
      tbl.ajuste.mes  <- tibble::tibble(mes_num = mes, 
                                        umbral.precipitacion = umbral.precipitacion.mes)
      # --- Almacenar parametros y resultados de ajuste 
      return(tbl.ajuste.mes)
      
    })
  
  # --- Realizar el test que identifica precipitaciones diarias extremas
  resultado.RV06 <- registros.pendientes %>%
    dplyr::filter(variable_id == "prcp") %>%
    dplyr::mutate(mes_num = lubridate::month(fecha)) %>%
    dplyr::left_join(ajuste.gamma, by = "mes_num") %>%
    # --- Identificar registros con precipitacion mayor al cuantil limite
    dplyr::mutate(pasa_test.RV06 = (valor <= umbral.precipitacion)) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.RV06)
  
  return(resultado.RV06)
  
}  # Fin de funcion TestRangoVariable06()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Rango Variable 07 (RV07) - SOLO PARA AMPLITUD TERMICA ----

# --- Este test implementa filtro 2.3 de INTA Clima y Agua (Argentina)
# --- Se calculan media y dispersion de amplitudes termicas diarias para cada mes del anio.
# --- Valores sospechosos son los que estan a mas de un cierto numero
# --- de desvios estandar respecto de la media.

TestRangoVariable07 <- function(registros.pendientes, n.desviaciones.estandar, 
                                min.datos.mes, registros.historicos) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) || is.null(n.desviaciones.estandar) ||
      is.null(min.datos.mes) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.RV07 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Calculo amplitud termica diaria para los registros históricos
  amplitud.historicos <- registros.historicos %>%
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("tmax", "tmin")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::mutate(amplitud = tmax - tmin)
  
  # Si no hay datos para seguir el analisis se retorna solo las columnas
  if (nrow(amplitud.historicos) == 0) return(empty_result)
  
  # Caluclar estadísticas mensuales
  estadisticas <- CalcularEstadisticasDescriptivas(fechas = dplyr::pull(amplitud.historicos, fecha), 
                                                   valores = dplyr::pull(amplitud.historicos, amplitud), 
                                                   min.cantidad.datos = min.datos.mes,
                                                   agrupar.por = "mes")
  # Seleccionar estadisticos a ser utilizados
  estadisticas <- estadisticas %>% dplyr::select(mes_num, media_biweight, desviacion_estandar_biweight)
  
  # Se obtiene, del archivo de parametrizacion, el numero de desviaciones estandar
  # que permite identificar "sospechosos" para la varibale analizada
  min.N.sd  <- n.desviaciones.estandar[["amplitud.termica.diaria"]] 
  
  # Aquí se evalua el test,
  # --- Un valor x pasa el test si a <= x <= b, 
  # --- con a = media - min.N.sd * desviacion_estandar
  # ---   y b = media + min.N.sd * desviacion_estandar
  resultado.RV07 <- registros.pendientes %>%
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id == "tmax" | variable_id == "tmin") %>%
    # calculo amplitudes para los registros pendientes
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::mutate(amplitud = tmax - tmin) %>%
    tidyr::gather(key = variable_id, value = valor, tmax:tmin) %>% 
    dplyr::arrange(fecha) %>%
    # agrego estadisticos computados
    dplyr::mutate(mes_num = lubridate::month(fecha)) %>%
    dplyr::left_join(estadisticas, by = "mes_num") %>%
    # se evalua el valor analizado y se agrega una variable 
    # booleana que indica si el test fue superado o no
    dplyr::mutate(pasa_test.RV07 = (amplitud >= media_biweight - min.N.sd * desviacion_estandar_biweight) &
                    (amplitud <= media_biweight + min.N.sd * desviacion_estandar_biweight)) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.RV07)
  
  return(resultado.RV07)
  
}  # Fin de funcion TestRangoVariable07()
# ------------------------------------------------------------------------------
