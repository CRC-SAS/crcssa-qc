

# -----------------------------------------------------------------------------#
# --- Definición de función ValorEnRango() ----

# Esta funcion determina si un valor esta dentro de un rango aceptable definido
# por un limite inferior (argumento "minimo") y un limite superior
# (argumento "maximo").
# Los límites están incluidos dentro del rango permitido (o sea, son
# considerados validos).
# Es decir, si x >= limite.inferior _Y_ x <= limite superior,
# la función devuelve el valor TRUE. De otra manera, devuelve FALSE.
# Para valores faltantes (NA), La función devuelve el resultado NA.

ValorEnRango <- function(valor, minimo, maximo) {
  if (!is.null(minimo) && !is.null(maximo) && !all(is.na(minimo)) && !all(is.na(maximo))) {
    resultado <- (ifelse((valor >= minimo & valor <= maximo), TRUE, FALSE))
  } else {
    # Argumentos "minimo" o "maximo" no esta definidos
    resultado <- (rep(NA, times = length(valor)))
  }
  
  return(resultado)
  
}# Fin de función ValorEnRango()
# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función DetectarValoresMuyRepetidos() ----

# Esta función detecta secuencias de valores repetidos mas largas que
# el umbral definido por el argumento "max.repetidos".

DetectarValoresMuyRepetidos <- function(fecha, valor, max.repetidos) {
  
  # Crear una tabla con indices de comienzo y final, largo y duracion
  # de ocurrencias consecutivas de un valor determinado
  secuencias <- DetectarAnalizarSecuencias(fecha, valor)
  
  # Filtrar secuencias muy largas de valores consecutivos
  sec.largas <- secuencias %>%
    dplyr::filter(largo > max.repetidos)
  
  # Por ahora todos los valores devuelven se definen como TRUE.
  resultado <- rep(TRUE, times = length(fecha))
  
  # Para todos los registros en las secuencias identificadas como sospechosas
  # definir columna pasa.test como FALSE
  if (nrow(sec.largas) > 0) {
    purrr::walk(
      .x = 1:nrow(sec.largas),
      tabla.repetidos = sec.largas,
      .f = function(i, tabla.repetidos) {
        uuu <- seq(from = as.integer(tabla.repetidos[i, 'cmzo']),
                   to = as.integer(tabla.repetidos[i, 'fin']),
                   by = 1)
        resultado[uuu] <<- FALSE
      })
  }
  
  return(resultado)
  
} # Fin de función DetectarValoresMuyRepetidos()
# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función DetectarSecuenciasSecasMuyLargas -----

# Este test identifica secuencias muy largas de días secos (con prcp <= 0.1 mm),
# o secuencias muy largas de días lluviosos (con prcp > 0.1 mm).
# Para definir secuencias secas "muy largas" se calcula un percentil alto (ej., 99%) 
# para el largo de las secuencias secas/lluviosas que comienzan en cada mes.

DetectarSecuenciasSecasMuyLargas <- function(fecha, valor, fecha.hist, valor.hist, 
                                             umbral.prcp, percentil.sec.larga, 
                                             tipo.dia = c("seco", "lluvioso")) {
  
  # se toma valores por defecto para ciertos parámetros
  if (base::missing(umbral.prcp)) umbral.prcp = 0.1
  if (base::missing(percentil.sec.larga)) percentil.sec.larga = 0.999
  if (base::missing(tipo.dia)) tipo.dia = "seco"
  
  # Crear una tabla con indices de comienzo y final, largo y duracion
  # de ocurrencias consecutivas de un valor historico determinado
  tipo.dias.hist <- dplyr::if_else(valor.hist <= umbral.prcp, "seco", "lluvioso")
  secuencias.hist <- DetectarAnalizarSecuencias(fechas = fecha.hist, 
                                                valores = tipo.dias.hist)
  
  # Calucular umbral para cada mes, en base a las secuencias históricas
  umbral.largo.mes <- secuencias.hist %>% 
    dplyr::filter(valor == tipo.dia) %>%
    dplyr::group_by(mes_num = lubridate::month(fecha.cmzo)) %>%
    dplyr::summarise(umbral.sec.larga = quantile(x = largo, 
                                                 probs = percentil.sec.larga, 
                                                 na.rm = TRUE))
  
  # Crear una tabla con indices de comienzo y final, largo y duracion
  # de ocurrencias consecutivas de un valor historico determinado
  tipo.dias <- dplyr::if_else(valor <= umbral.prcp, "seco", "lluvioso")
  secuencias <- DetectarAnalizarSecuencias(fechas = fecha, 
                                           valores = tipo.dias)
  
  # Detectar secuencias muy largas, para esto se usa el umbral que fue calculado 
  # previamente a partir de las secuencias detectadas en los datos históricos
  sec.largas <- secuencias %>%
    dplyr::filter(valor == tipo.dia) %>%
    dplyr::mutate(mes_num = lubridate::month(fecha.cmzo)) %>%
    dplyr::left_join(umbral.largo.mes, by = "mes_num") %>% dplyr::select(-mes_num) %>%
    dplyr::filter(largo >= umbral.sec.larga)
  
  # Por ahora todos los valores devuelven se definen como TRUE.
  resultado <- rep(TRUE, times = length(fecha))
  
  # Para todos los registros en las secuencias identificadas como sospechosas
  # definir columna pasa.test como FALSE
  if (nrow(sec.largas) > 0) {
    purrr::walk(
      .x = 1:nrow(sec.largas),
      tabla.repetidos = sec.largas,
      .f = function(i, tabla.repetidos) {
        uuu <- seq(from = as.integer(tabla.repetidos[i, 'cmzo']),
                   to = as.integer(tabla.repetidos[i, 'fin']),
                   by = 1)
        resultado[uuu] <<- FALSE
      })
  }
  
  return(resultado)
  
} # Fin de funcion DetectarSecuenciasSecasOnoMuyLargas()
# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función DetectarSecuenciasMuyLargas -----

# Este test divide/agrupa los datos en dos grupos, en base al parametro "umbral.agrupador".
#
# Estos grupos son: 
# 1-"menor.igual.umbral" valores menores o iguales al umbral y
# 2- "mayor.a.umbral" valores mayores a "umbral.agrupador".
# (esto se hace tanto para los valores históricos, como para los valores pendientes)
#
# Luego,
# permite la selección de uno de los grupos definidos en el paso previo, 
# mediante el parámetro "grupo.objetivo".
#
# Una vez seleccionado uno de los dos grupos, 
# El test detecta y analiza las secuencias de valores repetidos en los valores históricos
# agrupados y calcula, para estas secuencias, el percentil indicado por el parámetro 
# "persentil.sec.larga". Con esto se conoce un umbral que permite detectar secuencias 
# cuyo largo las situa sobre el percentil definido por "persentil.sec.larga".
#
# EJEMPLO - DETECTAR SECUENCIAS SECAS MUY LARGAS
#
# Si queremos identificar secuencias largas de días secos, entonces "umbral.agrupador"
# es el umbral por sobre el cual el día es considerado lluvioso (generalmente 0.1).
# Como queremos identificar secuencias largas de días secos, nos interesa el grupo 
# menor.igual.umbral, es decir, días con prcp <= 0.1
# 


DetectarSecuenciasMuyLargas <- function(fecha, valor,
                                        fecha.hist, valor.hist,
                                        percentil.sec.larga, umbral.agrupador, 
                                        grupo.objetivo = c("menor.igual.umbral", 
                                                           "mayor.a.umbral")) {
  
  # se toma valores por defecto para ciertos parámetros
  if (base::missing(percentil.sec.larga)) percentil.sec.larga = 0.999
  if (base::missing(umbral.agrupador)) umbral.agrupador = 0.1
  if (base::missing(grupo.objetivo)) grupo.objetivo = "menor.igual.umbral"
  
  # Crear una tabla con indices de comienzo y final, largo y duracion
  # de ocurrencias consecutivas de un valor historico determinado
  valores.hist.agrupados <- dplyr::if_else(valor.hist <= umbral.agrupador, 
                                           "menor.igual.umbral", "mayor.a.umbral")
  secuencias.hist <- DetectarAnalizarSecuencias(fechas = fecha.hist, 
                                                valores = valores.hist.agrupados)
  
  # Calcular umbral para cada mes, en base a las secuencias históricas
  umbral.largo.mes <- secuencias.hist %>% 
    dplyr::filter(valor == grupo.objetivo) %>%
    dplyr::group_by(mes_num = lubridate::month(fecha.cmzo)) %>%
    dplyr::summarise(umbral.sec.larga = quantile(x = largo, 
                                                 probs = percentil.sec.larga, 
                                                 na.rm = TRUE))
  
  # Crear una tabla con indices de comienzo y final, largo y duracion
  # de ocurrencias consecutivas de un valor historico determinado
  valores.agrupados <- dplyr::if_else(valor <= umbral.agrupador, 
                                      "menor.igual.umbral", "mayor.a.umbral")
  secuencias <- DetectarAnalizarSecuencias(fechas = fecha, 
                                           valores = valores.agrupados)
  
  # Detectar secuencias muy largas, para esto se usa el umbral que fue calculado 
  # previamente a partir de las secuencias detectadas en los datos históricos
  sec.largas <- secuencias %>%
    dplyr::filter(valor == grupo.objetivo) %>%
    dplyr::mutate(mes_num = lubridate::month(fecha.cmzo)) %>%
    dplyr::left_join(umbral.largo.mes, by = "mes_num") %>% dplyr::select(-mes_num) %>%
    dplyr::filter(largo >= umbral.sec.larga)
  
  # Por ahora todos los valores devuelven se definen como TRUE.
  resultado <- rep(TRUE, times = length(fecha))
  
  # Para todos los registros en las secuencias identificadas como sospechosas
  # definir columna pasa.test como FALSE
  if (nrow(sec.largas) > 0) {
    purrr::walk(
      .x = 1:nrow(sec.largas),
      tabla.repetidos = sec.largas,
      .f = function(i, tabla.repetidos) {
        uuu <- seq(from = as.integer(tabla.repetidos[i, 'cmzo']),
                   to = as.integer(tabla.repetidos[i, 'fin']),
                   by = 1)
        resultado[uuu] <<- FALSE
      })
  }
  
  return(resultado)
  
} # Fin de funcion DetectarSecuenciasSecasOnoMuyLargas()
# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función IdentificarOutliersConAnomalize() ----

# Basado en paquete "anomalize" en CRAN - Abril 2018

IdentificarOutliersConAnomalize <- function(fechas, valores,
                                            metodo.anomalias, 
                                            alpha = 0.05, 
                                            max_anoms = 0.1,
                                            verbose = FALSE) {
  
  if (! all(class(fechas) %in% c("POSIXct", "POSIXt")) )
    stop("El argumento 'fechas' debe ser de clase POSIXt o POSIXct")
  
  if (is.null(valores))
    stop("Argumento 'valores' no esta definido")
  
  if (is.null(metodo.anomalias) || ! (metodo.anomalias %in% c("gesd", "iqr"))) {
    stop("Metodo para calculo de anomalias invalido")
  }
  
  if ("anomalize" %in% rownames(installed.packages()) == FALSE)
    futile.logger::flog.warn(paste(
      "No se puede correr la funcion IdentificarAnomalias si no se",
      "instala previamente el paquete anomalize"))
  
  # i. Realizar descomposicion STL con stlplus en caso que metodo.tendencia sea stl
  descomposicion <- stlplus::stlplus(x = valores, t = fechas,
                                     n.p = 365.25, s.window = 'periodic', 
                                     s.degree = 1, t.degree = 2)$data %>% 
    # Transformar la salida a tibble
    tibble::as_tibble() %>% 
    # Agregar las fechas (stplus no las retornar en el df $data)
    dplyr::mutate(fecha = fechas) %>% 
    dplyr::select(fecha, dplyr::everything()) %>%
    # Transformar el tibble a tibbletime
    tibbletime::as_tbl_time(index = fecha) %>%
    # Renombrar variables para que el df se asemeje a la salida del paquete anomalize
    dplyr::rename(observed = raw, season = seasonal) %>%
    # Reemplazar valores faltantes de 'remainder' con el valor 0.
    dplyr::mutate(remainder = ifelse(is.na(remainder), 0.0, remainder)) %>%
    # Reemplazar valores faltantes en 'observed' con la suma de season y trend
    dplyr::mutate(observed = ifelse(is.na(observed), season + trend, observed))
  
  # ii. Deteccion de anomalias
  anomalias <- descomposicion %>%
    anomalize::anomalize(target = remainder,
                         method = metodo.anomalias, 
                         alpha = alpha,
                         max_anoms = max_anoms,
                         verbose = verbose)
  
  # iii. Devolver TRUE cuando el dato no esta faltante y fue detectado como anomalia
  #      Devolver FALSE en caso contrario
  anomalias %>%
    dplyr::mutate(outlier = dplyr::if_else(! is.na(observed), anomaly == "Yes", FALSE)) %>%
    dplyr::pull(outlier)
  
} # Fin de funcion IdentificarOutliersConAnomalize()
# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función IdentificarPicos ----

# Este test identifica PICOS EXTREMOS ("bleeps" o "spikes") cortos en
# los valores de una variable determinada.
# Un pico se identifica como un valor que es mayor o menor que los dos
# valores adyacentes. Por ejemplo:
#   valor_T-1 < valor_T > valor_T+1 (pico positivo) o
#   valor_T-1 > valor_T < valor_T+1 (pico negativo).
# Se seleccionan picos de duracion igual a UN SOLO registro porque este
# tipo de outliers son muy frecuentes en datos sub-diarios de estaciones
# automaticas (ver: Fiebrich et al. 2010,
# J. OF ATMOSPHERIC AND OCEANIC TECHNOLOGY,27, 1565-1582).
#
# Para decidir si el registro para el timestamp (fecha/hora) T puede ser un outlier
# el test calcula (1) un estimador resistente de tendencia central (la mediana)
# y (2) un estimador resistente de dispersion (MAD) usando todos los valores
# dentro de una ventana de ancho N centrada en el registro para timestamp T.
# N debe ser impar. de modo que la ventana vaya desde T-floor(N/2) a T + floor(N/2).
# Por ejemplo, si el ancho de la ventana es 3, se calcula la mediana y
# MAD para las fechas/horas T-1, T y T+1.
# Luego se calcula el valor absoluto de la diferencia entre el valor para
# la fecha/hora T y la mediana de todos los valores en la ventana.
# Esta diferencia se compara con un umbral que se define como el maximo de
# (a) un umbral calculado en base al MAD de valores en la ventana o
# (b) un umbral minimo.
# El umbral calculado es el MAD de todos los registros en la ventana multiplicado
# por un factor (el argumento "factor.mad") definido en el archivo de
# configuracion para cada variable analizada. Como la funcion mad() en R devuelve
# un valor ya escalado para coincidir con la desviacion standard de una
# distribucion normal, el umbral calculado es el numero de desvios aceptables
# con respecto a la diferencia absoluta entre el valor T y la mediana de la ventana.
# Un valor tipico para este factor es 5 o 6.
# Puede ocurrir que el valor del umbral calculado sea muy bajo si los valores en
# la ventana tienen poca dispersion, por lo que tambien se especifica el
# argumento "umbral.minimo" para cada variable en el archivo de configuracion.
# El umbral finalmente utilizado por el test compara el  umbral calculado y
# el umbral minimo y selecciona el valor mayor de estas dos cantidades.
# Por ultimo, para ser identificado como outlier, la diferencia entre
# la fecha/hora T y la fecha/hora T-1 no debe ser mayor que el intervalo
# EN DIAS definido por argumento "dif.max.dias".

IdentificarPicos <- function(fecha, valor,
                             ancho.ventana, factor.mad,
                             umbral.minimo, dif.max.dias,
                             graficar.resultados = FALSE) {
  
  # Codigo usado para probar la funcion
  # set.seed(12)
  # jj1 <- rnorm(1000, mean = 30, sd = 4)
  # jj2 <- sort(sample(1:length(jj1), size = 30, replace = FALSE))
  # jj1[jj2] <- jj1[jj2] * sample(c(-2, 2), size = length(jj2), replace = TRUE)
  # valor <- jj1
  # fecha <- seq(from = as.Date('2000-01-01'), by = 'days', length = length(jj1))
  # ancho.ventana = 359
  # factor.mad = 3
  # umbral.minimo = 2
  # dif.max.dias =2
  # graficar.resultados = TRUE
  
  if (is.null(valor))
    stop("Argumento x no esta definido")
  
  if (! all(class(fecha) %in% c("Date", "POSIXct", "POSIXt")) )
    stop("El argumento fecha debe ser de clase Date o POSIXt o POSIXct")
  
  if (is.null(ancho.ventana)) {
    stop("El ancho de la ventana movil no esta definido")
  } else {
    if (ancho.ventana %% 2 == 0) {
      stop("El ancho de la ventana debe ser un numero impar")
    }
  }
  
  if (is.null(factor.mad))
    stop("El factor que multiplica el MAD no esta definido")
  
  if (is.null(umbral.minimo))
    stop("El umbral minimo a usar si MAD * factor.mad es bajo NO esta definido")
  
  if (is.null(dif.max.dias))
    stop("La diferencia maxima entre fechas no esta definida")
  
  # Verificar que el largo de la ventana movil utilizada sea menor al largo
  # de la cantidad de datos a verificar
  
  if (length(valor) < ancho.ventana) {
    futile.logger::flog.warn(
      "La ventana movil es demasiado ancha para el largo de datos a analizar")
    return(rep(NA, length.out = length(valor)))
  }
  
  # Hacer calculos iniciales de diferencias entre valores
  # para fechas/horas T-1, T, y T+1
  tt1 <- tibble::as_tibble(
      x = data.frame(fecha = fecha, valor = valor),
      .name_repair = "unique") %>%
    tibbletime::as_tbl_time(index = fecha) %>%
    dplyr::mutate(valor.ant = xts::lag.xts(valor, k = 1, na.pad = TRUE)) %>%
    dplyr::mutate(valor.sig = xts::lag.xts(valor, k = -1, na.pad = TRUE)) %>%
    dplyr::select(fecha, valor.ant, valor, valor.sig) %>%
    dplyr::mutate(fecha.ant = xts::lag.xts(fecha, k = 1, na.pad = TRUE)) %>%
    dplyr::mutate(dif.fecha = difftime(fecha, fecha.ant,
                                       units = 'days')) %>%
    dplyr::mutate(dif.ant = valor - valor.ant,
                  dif.sig = valor.sig - valor) %>%
    dplyr::mutate(signo.dif.ant = sign(dif.ant),
                  signo.dif.sig = sign(dif.sig)) %>%
    dplyr::mutate(es.pico = ifelse(
      (signo.dif.ant != signo.dif.sig) &
        (signo.dif.ant != 0) &
        (signo.dif.sig != 0),
      TRUE, FALSE))
  
  # Convertir tibble con fecha y valor a xts para poder aplicar
  # funciones a ventanas moviles
  tt2 <- tibble::as_tibble(tt1) %>%
    dplyr::select(fecha, valor) %>%
    dplyr::rename(date = fecha) %>%
    tbl2xts::tbl_xts(.)
  tt2$roll.median <- zoo::rollapply(tt2$valor, width = ancho.ventana,
                                    FUN = median, na.rm = TRUE, fill = NA, align = "center")
  tt2$roll.mad <- zoo::rollapply(tt2$valor, width = ancho.ventana,
                                 FUN = mad, na.rm = FALSE, fill = NA, align = "center")
  tt3 <- tbl2xts::xts_tbl(tt2)
  # Juntar los dos tibbles anteriores y hacer resto de calculos
  tt4 <- dplyr::left_join(tt1, tt3, by = c("fecha" = "date", "valor")) %>%
    dplyr::mutate(val.menos.mediana = valor - roll.median) %>%
    dplyr::mutate(umbral.calc = roll.mad * factor.mad,
                  umbral.minimo = umbral.minimo) %>%
    dplyr::mutate(umbral.final = pmax(umbral.calc, umbral.minimo)) %>%
    dplyr::mutate(es.outlier = ifelse( ((es.pico == TRUE) &
                                          (abs(val.menos.mediana) > umbral.final)) |
                                         (dif.fecha > dif.max.dias),
                                       TRUE, FALSE))
  
  # Graficar resultados
  if (graficar.resultados == TRUE) {
    
    ggplot2::ggplot(data = tt4) +
      ggplot2::geom_line(mapping = ggplot2::aes(x = fecha, y = valor)) +
      ggplot2::geom_point(data = tt4[which(tt4$es.outlier), ],
                          mapping = ggplot2::aes(x = fecha, y = valor),
                          shape = 19, size = 2, col = 'tomato') +
      ggplot2::labs(x = "Fecha", y = "Valor") +
      ggplot2::ggtitle("Identificacion de picos") +
      ggplot2::theme_bw()
    ggplot2::ggsave('plot1.png')
    
    ggplot2::ggplot(data = tt4) +
      ggplot2::geom_line(mapping = ggplot2::aes(x = fecha,
                                                y = abs(val.menos.mediana)), col = 'grey60') +
      ggplot2::geom_point(data = tt4[which(tt4$es.outlier), ],
                          mapping = ggplot2::aes(x = fecha, y = abs(val.menos.mediana)),
                          shape = 19, size = 2, col = 'tomato') +
      ggplot2::labs(x = "Fecha", y = "Abs(Valor - mediana)") +
      ggplot2::ggtitle("Identificacion de picos - Desvio absoluto") +
      ggplot2::theme_bw()
    ggplot2::ggsave('plot2.png')
    
  }
  
  return(tt4$es.outlier) # Devolver valores (TRUE: identificado como outlier)
  
} # Definicion de funcion IdentificarPicos()
# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función BuscarDatosEstacionesVecinas() ----

# Esta función permite buscar datos de estaciones vecinas,

# OBS: si bien se limitan las vecinas a la cantidad indicada por el parámetro
# n.vecinas.consideradas, puede pasar que se retornen más, porque el control se 
# hace por variable, y puede ocurrir que una vecina no se considere para una 
# variable pero sí para la otra!!

BuscarDatosEstacionesVecinas <- function(est.vecinas, n.vecinas.consideradas,
                                         variables.consideradas, 
                                         fecha.min.pendientes, fecha.max.pendientes,
                                         registro.diario.facade, acotar.a.pendientes = FALSE,
                                         acotar.por.cant.dias = NULL, acotar.por.cant.meses = NULL) {
  
  # OBS:
  # Si acotar.por.cant.dias y acotar.por.cant.meses son ambos NULL, y además, acotar.a.pendientes es FALSE,
  # entonces se retornan todos los registros existentes!!!
  # Si acotar.por.cant.dias y acotar.por.cant.meses son ambos NULL, pero acotar.a.pendientes es TRUE,
  # entonces se retornan los registros cuya fecha esté entre fecha.min.pendientes y fecha.max.pendientes (incluyendo ambas fechas)!!!
  # Si acotar.por.cant.dias o acotar.por.cant.meses es distinto de NULL (sin importar el valor de acotar.a.pendientes),
  # entonces se acota por mes o por día, según lo especificado y se retornan los registros resultantes!!
  # Si acotar.por.cant.dias y acotar.por.cant.meses son ambos distintos de NULL, y además, acotar.a.pendientes es FALSE,
  # entonces no se acota nada y se retornan todos los registros existentes!!
  
  # Si no se especifica la cantidad de estaciones vecinas a ser consideradas, se utilizan todas!
  if (base::missing(n.vecinas.consideradas)) n.vecinas.consideradas = nrow(est.vecinas)
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(est.vecinas) || is.null(n.vecinas.consideradas) || is.null(variables.consideradas) ||
      is.null(fecha.min.pendientes) || is.null(fecha.max.pendientes) || is.null(registro.diario.facade)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, pero retornar una estructura que permita seguir la ejecución
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), valor = numeric())
  
  # Si no hay estaciones vecinas, no se puede seguir
  if (nrow(est.vecinas) <= 0) return(empty_result)
   
  # Parámetros para la búsqueda!
  fecha.busqueda.min <- NULL
  fecha.busqueda.max <- NULL
  
  if (acotar.a.pendientes &  is.null(acotar.por.cant.dias) & is.null(acotar.por.cant.meses)) {
    fecha.busqueda.min = fecha.min.pendientes
    fecha.busqueda.max = fecha.max.pendientes
  }
  
  if (!is.null(acotar.por.cant.dias) & is.null(acotar.por.cant.meses)) {
    # --- En general, se agregan días para completar la ventana inicial (centrada en el 
    # --- primer día pendiente) y la ventana (centrada en el último día pendiente)
    fecha.busqueda.min <- fecha.min.pendientes - lubridate::days(acotar.por.cant.dias)
    fecha.busqueda.max <- fecha.max.pendientes + lubridate::days(acotar.por.cant.dias)
  } 
  
  if (is.null(acotar.por.cant.dias) & !is.null(acotar.por.cant.meses)) {
    # --- La fecha inferior es el primer día del mes anterior al primer mes pendiente
    fecha.busqueda.min <- lubridate::floor_date(fecha.min.pendientes, unit="month") %m-% 
      base::months(acotar.por.cant.meses)
    # --- La fecha superior es el último día del mes posterior al ultimo mes pendiente
    fecha.busqueda.max <- lubridate::ceiling_date(fecha.max.pendientes, unit="month") %m+% 
      base::months(acotar.por.cant.meses) - lubridate::days(1) # -1 para tomar el último día del mes
    # --- Resumiendo, para correr el test se agrega un mes previo y un mes posterior a los pendientes!!
    # --- Este mes se debe descartar del análisis de los pendientes porque podrían no ser correctos!!
  }
  
  # --- Se ordenan las vecinas
  vecinas_ordenadas <- est.vecinas %>% dplyr::arrange(distancia)
  
  
  # --- Se obtienen los datos requeridos
  registros.est.vecinas <- NULL
  for (variable_id in variables.consideradas) {
    est.con.datos <- 0
    for (omm_id in vecinas_ordenadas$omm_id) {
      
      if (est.con.datos >= n.vecinas.consideradas) 
        break
      
      datos.de.estacion <- registro.diario.facade$buscar(omm_id = omm_id, variable_id = variable_id,
                                                         fecha.desde = fecha.busqueda.min, 
                                                         fecha.hasta = fecha.busqueda.max)
      v.periodo.critico <- datos.de.estacion %>% 
        dplyr::filter(fecha >= fecha.min.pendientes & fecha <= fecha.max.pendientes) %>% dplyr::pull(valor)
      
      if (all(is.na(v.periodo.critico))) 
        next  
      
      est.con.datos <- est.con.datos + 1
      datos.de.estacion$estado <- as.character(datos.de.estacion$estado) # para evitar warnings
      registros.est.vecinas %<>% dplyr::bind_rows(datos.de.estacion)
      
    }
  }
  
  # Si no se encontró ningún vecino con datos no se puede seguir
  if (is.null(registros.est.vecinas)) return(empty_result)
  
  # --- Se ordenan los registros y se seleccionan solo las columnas requeridas
  registros.est.vecinas <- registros.est.vecinas %>%
    dplyr::arrange(match(omm_id, vecinas_ordenadas)) %>%
    dplyr::select(omm_id, fecha, variable_id, valor)
  
  return(registros.est.vecinas)
  
}

# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función PrepararDatosParaRegresion() ----

# Esta función prepara los datos para la ejecución de las funciones:
# 1- RealizarRegresionesEspaciales
# 2- RealizarRegresionesEspaciales2

PrepararDatosParaRegresion <- function(estacion, registros.pendientes.estacion, otros.registros.de.la.estacion, 
                                       estaciones.vecinas, registros.estaciones.vecinas, n.vecinas.a.considerar,
                                       variables.a.considerar) {
  
  # DATOS ESTACION CENTRAL
  
  # De los registros pendientes, se toman solo aquellos asociados a las variables analizadas 
  datos.pendientes.estacion <- registros.pendientes.estacion %>%
    dplyr::filter(variable_id %in% variables.a.considerar) %>%
    dplyr::select(omm_id, fecha, variable_id, valor)
  
  # De los registros completos de la estación, se toman solo aquellos asociados a las variables analizadas
  otros.datos.de.la.estacion <- otros.registros.de.la.estacion %>%
    dplyr::filter(variable_id %in% variables.a.considerar) %>%
    dplyr::select(omm_id, fecha, variable_id, valor) 
  
  # Datos pendientes combinados con los otros datos de la estación
  datos.completos.estacion <- SmartBind(datos.pendientes.estacion, otros.datos.de.la.estacion, "valor") %>%
    tidyr::complete(fecha = base::seq.Date(min(fecha), max(fecha), by = "days"))
  
  
  # DATOS ESTACIONES VECINAS
  
  # De los registros de las estaciones vecinas, se toman solo aquellos  
  # asociados a las variables analizadas
  datos.estaciones.vecinas <- registros.estaciones.vecinas %>% 
    dplyr::filter(variable_id %in% variables.a.considerar) %>%
    dplyr::select(omm_id, fecha, variable_id, valor) 
  
  # Puede que alguna de las vecinas consideradas no tenga datos, se las excluye
  est.vecinas.con.datos <- estaciones.vecinas %>%
    dplyr::filter(omm_id %in% unique(datos.estaciones.vecinas$omm_id)) %>%
    dplyr::arrange(distancia)
  
  
  # DATOS A SER PREPARADOS (TODOS LOS DATOS!!, ES DECIR, 
  # LOS DE LA ESTACIÓN CENTRAL MÁS LOS DE LAS ESTACIONES VECINAS)
  
  # El orden correcto para las estaciones, desde la central hasta la vecina más lejana
  orden.estaciones <- c(estacion$omm_id, est.vecinas.con.datos$omm_id) 
  
  # Selección de los datos a ser utilizados para la realización de la regresión
  datos.a.ser.preparados <- datos.completos.estacion %>% # A todos los datos de la estación central
    dplyr::union(datos.estaciones.vecinas) %>% # Se agregan los datos de las estaciones vecinas
    dplyr::arrange(match(omm_id, orden.estaciones), fecha) # Se ordenan las vecinas por distancia!!
  
  
  # DATOS PREPARADOS, RESULTADO FINAL
  
  # Finalmente,  
  # Se preparan los datos para que tengan el formato requerido por la
  # función RealizarRegresionesEspaciales, que es la que realiza regresiones 
  # para datos entre la estacion central y cada estacion vecina.
  
  datos.preparados <- datos.a.ser.preparados %>%
    # Transformación o formato ancho
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    tidyr::spread(key = omm_id, value = valor) %>%
    # Se establece el orden correcto para las columnas
    dplyr::select(fecha, variable_id, as.character(orden.estaciones)) %>%
    # Renombramiento de las columnas
    dplyr::rename(central = toString(estacion$omm_id)) %>%
    dplyr::rename_at(.vars = as.character(est.vecinas.con.datos$omm_id),
                     .funs = ~paste0("vec", 1:nrow(est.vecinas.con.datos)))
  
  return (datos.preparados)
  
}

# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función RealizarRegresionesEspaciales() ----

# Esta función se usa como parte de los tests de consistencia espacial. 
# La función realiza el Spatial Regression Test (SRT) o Test de Regresion Espacial
# descrito en:
# Hubbard et al 2005, "Performance of Quality Assurance Procedures for an Applied
# Climate Information System", Journal of Atmospheric and Oceanic Technology 22,
# pages 105-112.

RealizarRegresionesEspaciales <- function(x, reg.esp.min.datos, reg.esp.min.vecinos, reg.esp.min.corr) {
  
  #   x <- datos.vecinos3[554:644, ]   # 600
  #   x <- datos.vecinos3[715:805, ]
  #   x <- datos.vecinos3[955:1045, ]	
  #   x <- datos.vecinos3[304:394, ]
  #   x <- datos.vecinos3[4412:4502, ]
  #   x <- datos.vecinos3[12724:12814, ]
  #   x <- datos.vecinos3[13620:13710, ]  # 13665
  #   x <- datos.vecinos3[7658:7748, ]
  
  
  # Dibujar series para ventana de 91 días
  # centrada en 22 de agosto 1962 
  
  #plot.zoo(x, plot.type="single",
  #		col=c(rep("grey70", 3), "tomato"),
  #		lwd = c(1,1,1,2))
  #		points(x[46, 1], pch=21)	
  
  # x1 <- x[, "central"] - x[, "vec1"]
  # x2 <- x[, "central"] - x[, "vec2"]
  # x3 <- x[, "central"] - x[, "vec3"]
  
  # rollapply espera un data frame con los datos para la ventana
  # Log.info("Trabajando en una ventana de 91 dias...")
  x <- as.data.frame(x, stringsAsFactors=FALSE) %>% 
    purrr::modify_if(colnames(.) == "fecha", as.Date) %>% 
    purrr::modify_if(colnames(.) != "fecha", as.double)
  
  
  # --- Definir el número de estaciones vecinas.
  
  n.vecinos <- length(colnames(x)[grepl("vec", colnames(x))])		# Número de estaciones vecinas
  
  # --- Definir la ventana de tiempo (en días) para la cual se realizarán
  # --- las regresiones entre estaciones vecinas.
  # --- El ancho de la ventana debe ser un número IMPAR de modo de poder
  # --- definir claramente la posición central de la ventana.
  # --- Por ejemplo, si la ventana tiene 11 días, la posición central es la 6.
  # --- Si el ancho de la ventana NO es impar, se agrega 1 al ancho para que sea impar.
  
  ancho <- nrow(x)		# Ancho de la ventana
  #ancho <- ancho.ventana
  
  if (ancho %% 2 == 0) {
    futile.logger::flog.warn(paste(
      "El ancho de la ventana debe ser un numero impar...se agrega 1 al ancho especificado."))
    ancho <- ancho + 1  # Si ancho es par, agregar 1 al ancho de la ventana
  }
  
  centro <- ceiling(ancho / 2)		# Indice de la posición central en la ventana temporal
  
  # --- Definir (a) el número mínimo de datos dentro de la ventana para cada estación y
  # --- (b) el número mínimo de estaciones vecinas con suficientes datos en la ventana.
  # --- Estos umbrales se leen del archivo de configuración.
  
  min.datos.en.ventana <- reg.esp.min.datos 			# Número mínimo requerido de datos por estación en ventana
  min.vecinos.en.ventana <- reg.esp.min.vecinos 	# Mínimo requerido de estaciones vecinas con datos en ventana
  
  # --- Contar cuantos datos NO FALTANTES hay en la ventana, tanto para la estación central
  # --- como para las estaciones vecinas.
  # --- El resultado es un vector de largo 1 + n.vecinos.
  
  n.datos.en.ventana <- apply(x, MARGIN = 2, FUN = function(x){length((x[!is.na(x)]))})
  
  # --- Verificar si el número de valores dentro de la ventana, tanto para la estación central
  # --- como para los vecinos es suficiente para hacer las regresiones.
  # --- También verificar si hay un número mínimo de estaciones vecinas con suficientes datos.	
  
  central.tiene.datos <- n.datos.en.ventana["central"] >= min.datos.en.ventana # Resultado es T o F	
  
  vecinos.tienen.datos <- n.datos.en.ventana[grepl("vec", colnames(x))] >=
    min.datos.en.ventana
  
  suficientes.vecinos <- length(vecinos.tienen.datos[vecinos.tienen.datos == TRUE]) >=
    min.vecinos.en.ventana	
  
  # Para hacer la regresión entre valores para una estación vecina y
  # valores en la estación central, tiene que haber suficientes pares
  # de valores. Si no hay al menos "min.datos.en.ventana" no se hace la regresión.
  
  suficientes.datos.para.regresion <- rep(NA, times = n.vecinos)
  names(suficientes.datos.para.regresion) <- paste0("vec", 1:n.vecinos)
  
  for (i in 1:length(suficientes.datos.para.regresion)) {		
    #  i <- 10
    tt1 <- paste("vec", i, sep="")	
    tt2 <- !is.na(x["central"]) & !is.na(x[tt1])
    tt3 <- length(which(tt2))
    tt4 <- tt3 > min.datos.en.ventana	
    suficientes.datos.para.regresion[i] <- tt4
  }
  
  rm(tt1,tt2,tt3,tt4)
  
  # --- Definir data.frame para guardar resultados de las regresiones con vecinos
  # --- para cada ventana temporal.
  # --- Este data.frame va a tener una columna para el valor observado en la estación central
  # --- y tantas otras columnas (definidas por n.vecinos) como estaciones vecinas haya, 
  # --- conteniendo el valor ESTIMADO para la estación central a partir de los datos
  # --- de cada estación vecina. 
  # --- El número de filas del data frame sera igual al ancho de la ventana temporal.
  
  estimaciones.ventana <- as.data.frame(matrix(NA,
                                               ncol = n.vecinos,  nrow = ancho,
                                               dimnames = list(NULL,  paste0("estim", 1:n.vecinos))))
  
  # --- Definir vector para guardar correlaciones para la ventana
  # --- entre los valores de la estación central y la estación vecina.
  
  correl <- rep(NA, times=n.vecinos)
  names(correl) <- paste0("corr.vec", 1:n.vecinos)
  
  # --- Definir vector para guardar errores standard de residuos
  # --- para cada estación vecina.
  
  esr <- rep(NA, times=n.vecinos)
  names(esr) <- paste0("esr.vec", 1:n.vecinos)
  
  # --- Si (1) la estación central tiene un número suficiente de datos
  # --- dentro de la ventana, y
  # --- (2) si hay un número suficiente de estaciones vecinas, y
  # --- (3) si hay un número suficiente de pares con datos para
  # --- la estación central y cada vecino, entonces se puede hacer la regresión
  # --- univariadas entre valores en estación central y
  # --- aquellas estaciones vecinas que tengan suficiente cantidad de datos.
  # --- La(s) columna(s) correspondientes a estaciones vecinas
  # --- que no pasen las tres condiciones detallada contendran NAs.
  
  if (central.tiene.datos & suficientes.vecinos) {	
    
    # La estación central SI tiene suficientes datos Y hay suficientes estaciones vecinas
    
    uuu <- which(suficientes.datos.para.regresion & vecinos.tienen.datos)
    
    for (j in uuu) {				
      # j <- 3
      datos.regresion <- zoo::coredata(x[, c("central", paste0("vec", j))])	
      
      # head(datos.regresion)
      # summary(datos.regresion)
      
      reg <- lm(datos.regresion[, "central"] ~
                  datos.regresion[, paste0("vec", j)],
                na.action="na.exclude")
      
      estimaciones.ventana[, paste0("estim", j)] <- fitted.values(reg) # valores estimados
      
      correl[j] <- sqrt(summary(reg)$r.squared)	# Coeficiente de correlación para este vecino
      
      esr[j] <- round(summary(reg)$sigma, 4) 		# Error estandard de residuos para este vecino
    }  
    
    # --- Eliminar valores estimados para columnas en "estimaciones.ventana" 
    # --- que tengan baja correlación con la estación central. 
    # --- El valor mínimo requerido para esta correlación se define en el archivo de configuración.
    # --- También poner como NA el indice D para esta columna. 
    
    correlacion.suficiente <- correl >= reg.esp.min.corr # Correlación menor que mínimo?
    tt1 <- which(!correlacion.suficiente) # Que columnas no tienen suficiente correlación?
    estimaciones.ventana[, tt1] <- NA # Columnas con correlación baja se anulan (como NA).
    
    esr[tt1] <- NA # Errores estandar de columnas con correlación baja se anulan (como NA).
    NA.centro <- ifelse(is.na(estimaciones.ventana[centro,]), TRUE, FALSE) # Vecinas con NA en el día "centro"
    tt2 <- which(NA.centro) # Vecinas con NA en el día "centro"
    esr[tt2] <- NA # Errores estandar de estaciones con NA en el día "centro".
    
    rm(tt1,tt2,NA.centro)
    
    # --- Para cada dia, calculamos una estimación ponderada (x.prima), 
    # --- basada en las estimaciones a partir de cada estación vecina con datos.
    
    # --- Los siguientes comandos implementan la ecuación (3) en
    # --- Hubbard et al 2005, "Performance of Quality Assurance Procedures for an Applied
    # --- Climate Information System", Journal of Atmospheric and Oceanic Technology 22,
    # --- pages 105-112.
    # --- Ver tambien: Hubbard, K. et al., 2012,
    # --- "Toward a Better Quality Control of Weather Data"
    # --- In: M.S.F. Nezhad (Editor), Practical Concepts of Quality Control. InTech.
    
    # NOTA: En la línea de abajo se usa la formulación sin elevar al cuadrado
    
    tt1 <- (estimaciones.ventana[centro, paste0("estim", 1:n.vecinos)]) ##** 2 	# (x sub i) ** 2	
    tt2 <- 1 / (esr ** 2)		
    tt3 <- sweep(tt1, MARGIN=2, tt2, `*`)		
    tt4 <- sum(tt3, na.rm=TRUE)
    tt5 <- sum(tt2, na.rm=TRUE)
    
    #x.prima <- round(sqrt(tt4 / tt5), 2)	# Si se usa el cuadrado al calcular tt1, usar esta línea	
    x.prima <- round(tt4 / tt5, 2)				# Si no se usa el cuadrado al calcular tt1, usar esta
    x.prima <- ifelse (is.nan(x.prima), NA, x.prima)
    x.prima <- ifelse (x.prima == 0, NA, x.prima)
    
    # --- Ahora calculamos un estimador ponderado del error standard (s.prima).
    # --- Las siguientes líneas implementan la ecuación (4)
    # --- en Hubbard et al. 2005 (ver cita arriba).
    
    tt7 <- sum(tt2, na.rm=TRUE) / length(tt2[!is.na(tt2)])	
    s.prima <- round(1 / (sqrt(tt7)), 2) 		# Despejamos s.prima en ecuación (4) de hubbard et al. 2005
    s.prima <- ifelse (is.nan(s.prima), NA, s.prima)
    s.prima <- ifelse (x.prima == 0, NA, s.prima)
    
    observados <- x[, "central"]
    
    # --- Guardar resultados relevantes en data.frame "resultados.ventana"
    
  } else {
    
    # La estación central no tiene suficientes datos o no hay suficientes estaciones vecinas
    
    #cat("Hay menos de", min.datos.en.ventana, "valores para la estación central
    #	o hay menos de", min.vecinos.en.ventana, "estaciones vecinas en esta ventana...\n\n")
    
    observados <- rep(NA, times=ancho)
    x.prima <- NA
    s.prima <- NA
    
  } # Fin de bloque en el cual hay NO suficientes datos
  
  # --- Guardar resultados relevantes en data.frame "resultados.ventana"
  
  if (is.element("fecha", colnames(x))) {

    resultados.ventana <- data.frame(fecha   = x[centro, "fecha"],
                                     central = observados[centro],
                                     x.prima = round(x.prima, 2),
                                     s.prima = round(s.prima, 2) ) 
    
    #resultados.ventana <- zoo::as.zoo(resultados.ventana, x[centro, "fecha"])

  } else {
    
    resultados.ventana <- data.frame(central = observados[centro],
                                     x.prima = round(x.prima, 2),
                                     s.prima = round(s.prima, 2) )
    
    #resultados.ventana <- zoo::as.zoo(resultados.ventana, centro)
    
  }
  
  return(resultados.ventana)
  
} # Fin de función RealizarRegresionesEspaciales()
# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función AproximarSerieOriginal ----

AproximarSerieOriginal <- function(x) {
  
  if (!zoo::is.zoo(x)) stop("No es serie zoo")
  
  datos.nuevos <- x * NA
  colnames(datos.nuevos) <- names(x)
  
  col.vecinos <- colnames(datos.nuevos)[2:ncol(datos.nuevos)]
  
  for (j in 1:length(col.vecinos)) {
    
    # j <- 3
    # Generar un data frame con los valores para (a) la estación central en el día i, y
    # (b-d) los valores para ESTA estación vecina en los días i-1, i e i+1.
    
    datos.este.vecino <- x[, col.vecinos[j]]
    datos.lag.mas.1 <- xts::lag.xts(datos.este.vecino, k=1, na.pad=TRUE)
    datos.lag.menos.1 <- xts::lag.xts(datos.este.vecino, k=-1, na.pad=TRUE)
    datos.3dias <- zoo::merge.zoo(x[, "central"],
                                  datos.lag.mas.1,
                                  datos.este.vecino,
                                  datos.lag.menos.1)
    colnames(datos.3dias) <- c("central", "dia.imenos1", "dia.i", "dia.imas1")
    
    # Calcular el valor absoluto de las diferencias para ESTA estación vecina
    # entre (a) el valor de la estación central en el dia central de la ventana de 3 dias,
    # y (b) los valores para esta estacion vecina para 
    # los 3 días centrados en la ventana.
    
    difs.3dias <- data.frame(dif1 = abs(datos.3dias[, "central"] - datos.3dias[, "dia.imenos1"]),
                             dif2 = abs(datos.3dias[, "central"] - datos.3dias[, "dia.i"]),
                             dif3 = abs(datos.3dias[, "central"] - datos.3dias[, "dia.imas1"]))
    colnames(difs.3dias) <- c("dia.imenos1", "dia.i", "dia.imas1")
    
    # Seleccionar la columna en difs.3dias con la menor
    # diferencia absoluta con respecto a la central
    
    col.min.dif <- rep(NA, times = nrow(difs.3dias))
    
    for (u in 1:nrow(difs.3dias)) {			
      if (all(is.na(difs.3dias[u,]))) {
        col.min.dif[u] <- NA
      } else {
        col.min.dif[u] <- which.min(difs.3dias[u, ])
      }
    }		
    
    # Seleccionar para este vecino la observación más cercana al día central
    # en la estación central
    
    for (k in 1:nrow(difs.3dias)) {
      datos.nuevos[k, 1] <- datos.3dias[k, "central"]
      datos.nuevos[k, col.vecinos[j]] <- datos.3dias[k, (col.min.dif[k] + 1)]
    }					
    
  }	# Fin de iteracion sobre cada veciono (columnas)
  
  return(datos.nuevos)
  
}  # Fin de AproximarSerieOriginal()
# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función RealizarRegresionesEspaciales2() ----

# --- Esta función se usa como parte de los tests de consistencia espacial. 
# --- La función realiza el test de regresión espacial descrito en 
# --- Durre et al., 2010, "Comprehensive Automated Quality Assurance of
# --- Daily Surface Observations", J. of Applied Meteorology and Climatology 49: 1615-1633.
# --- Este metodo tiene algunas diferencias con respecto al test de Hubbard et al.

RealizarRegresionesEspaciales2 <- function(serie, serie.aproximada,
                                           reg.esp.min.pares, 
                                           reg.esp.min.vecinos,
                                           reg.esp.max.vecinos, 
                                           reg.esp.min.corr) {
  
  #   x <- datos.vecinos3[900:990, ]
  #   x <- datos.vecinos3[304:394, ]
  #   x <- datos.vecinos3[4412:4502, ]
  #   x <- datos.vecinos3[18500:18590, ]
  #   x <- datos.vecinos3[555:645, ]
  #   x <- datos.vecinos3[9421:9511, ]
  #   x <- datos.vecinos3[16096:16186, ]
  #   x <- datos.vecinos3[16695:16739, ]
  
  #   serie <- datos.vecinos3
  
  # --- En este método las regresiones entre estaciones vecinas y la estación central
  # --- se estiman para cada mes/año (por ej., febrero de 1962).
  # --- El primer paso es encontrar los comienzos y fines de cada mes/año, y
  # --- agregar 15 días antes y 15 días después a esos límites.
  
  # --- Encontrar los índices de los comienzos y fines de cada mes/año
  # --- en la serie de entrada
  
  tt0 <- xts::endpoints(serie, on = "months", k = 1)
  
  # Guardar comienzo y fin de cada mes/año
  
  limites.mes.anios <- cbind(tt0[1:(length(tt0) - 1)] + 1, tt0[2:length(tt0)]) # Comienzo y fin de mes/año 								# Guardar comienzo/fin de mes/año
  n.mes.anios <- nrow(limites.mes.anios)	# Número de mes/años en serie
  
  # Construir ventanas para cada mes/año comenzando 15 días antes y
  # terminando 15 días después. Por ejemplo 
  
  tt2 <- cbind((limites.mes.anios[, 1] - 15), (limites.mes.anios[, 2] + 15))
  tt2[, 1] <- ifelse(tt2[, 1] <= 0, 1, tt2[, 1])	
  tt2[, 2] <- ifelse(tt2[, 2] > tt0[length(tt0)], tt0[length(tt0)], tt2[, 2])	
  
  limites.ventanas <- tt2
  
  rm(tt0, tt2); gc()
  
  # --- Antes de iterar sobre cada ventana temporal (mes/año +/- 15 días),
  # --- crear objetos para almacenar coeficientes de regresión, correlación,
  # --- e indices de Legates para cada ventana temporal.
  
  # --- Ordenada al origen (intercepción) de regresión
  
  coef.0 <- matrix(NA, nrow = n.mes.anios, ncol = (ncol(serie) - 1))
  colnames(coef.0) <- colnames(serie)[2:ncol(serie)] #colnames(serie[, 2:ncol(serie)])
  
  # --- Pendiente de regresion
  
  coef.1 <- matrix(NA, nrow = n.mes.anios, ncol = (ncol(serie) - 1))
  colnames(coef.1) <- colnames(serie)[2:ncol(serie)] #ccolnames(serie[, 2:ncol(serie)])
  
  # --- Coeficiente de correlación
  
  coef.corr <- matrix(NA, nrow = n.mes.anios, ncol = (ncol(serie) - 1))
  colnames(coef.corr) <- colnames(serie)[2:ncol(serie)] #colnames(serie[, 2:ncol(serie)])
  
  # --- Indice de concordancia d de Legates & McCabe
  
  indice.legates <- matrix(NA, nrow = n.mes.anios, ncol = (ncol(serie) - 1))
  colnames(indice.legates) <- colnames(serie)[2:ncol(serie)] #colnames(serie[, 2:ncol(serie)])
  
  # --- Producir una serie con los valores mas cercanos a la estacion central
  # --- para cada vecina usando una ventana de +/- 1 dia (3 dias en total).
  # serie.aproximada <- AproximarSerieOriginal(serie)
  # --- Comentado porque ahora esto se recibe como parámetro!!
  
  #  --- Iterar sobre cada mes/año
  
  for (i in 1:n.mes.anios) {
    
    #  i <- 253
    
    # Log.debug(paste("Trabajando en mes/año", i, "de", n.mes.anios,"..."))
    
    filas.a.extraer <- limites.ventanas[i, 1]:limites.ventanas[i, 2]	
    datos.ventana <- serie.aproximada[filas.a.extraer, ]
    
    # Para cada estación vecina, debe haber al menos 40 pares de valores
    # no faltantes para esa vecina y la estación central
    # (ver Durre et al. 2010, Apendice B, pagina 1631). 
    # En este caso usamos un valor diferente, definido en el archivo de configuración
    # y que se recibe como parámetro en esta función (param reg.esp.min.pares).
    # Seleccionar estaciones vecinas con al menos ese número de pares.
    # Debe haber un número mínimo de estaciones vecinas con suficientes pares.
    
    contar.pares <- function(x, y) {
      tt1 <- ifelse(!is.na(x) & !is.na(y), 1, 0)
      return(tt1)
    }
    
    tt2 <- data.frame(contar.pares(x = zoo::coredata(datos.ventana[, 2:ncol(datos.ventana)]),
                                   y = zoo::coredata(datos.ventana[, 1]) ))
    colnames(tt2) <- paste0("vec", 1:ncol(tt2))
    n.pares <- colSums(tt2)
    
    min.n.pares <- reg.esp.min.pares 		 # Mínimo número de pares no faltantes dentro de ventana
    min.n.vecinos <- reg.esp.min.vecinos # Mínimo número de estaciones vecinas con suficientes pares
    
    suficientes.pares <-  which(n.pares >= min.n.pares) + 1 # columnas para vecinos con suficientes pares
    
    if (length(suficientes.pares) < min.n.vecinos) {
      
      # --- Si no hay un número suficiente de estaciones
      # --- que tengan el mínimo de pares requeridos dentro de la ventana temporal,
      # --- no se puede hacer el test y los coeficientes de regresión y de Legates
      # --- se definen como NA		
      
      coef.0[i, ] <- NA
      coef.1[i, ] <- NA
      coef.corr[i, ] <- NA
      indice.legates[i, ] <- NA			
      
    } else {
      
      # --- En esta rama hay suficiente número de estaciones vecinas con
      # --- suficientes pares de datos (con la estación central) de modo
      # --- que se pueden hacer las regresiones.
      
      # --- Crear "datos.ventana.2" con las vecinas que tienen suficientes números de pares
      # --- con la estación central dentro de esta ventana temporal.
      
      datos.nuevos <- datos.ventana[, c("central", names(suficientes.pares))]
      
      rm(tt2, contar.pares, n.pares, min.n.pares); gc()		
      
      # ------------------------------------------------------------------------------- #
      
      # ------------------------------------------------------------------------------- #
      # --- Con los datos "aproximados", calcular el "index of agreement" de Legates & McCabe
      # --- Se usa la ecuacion B1 (pagina 1631) de Durre et al. 2010 (ver arriba). 	
      
      indice.d <- rep(NA, times = length(suficientes.pares)) 	# vector de índices de acuerdo
      names(indice.d) <- names(suficientes.pares)
      
      for (col_name in names(suficientes.pares)) {
        
        xx <- datos.nuevos[, "central"] 			# Datos para la estación central
        yy <- datos.nuevos[, col_name]	# Datos (nuevos) para estación vecina i
        yy.media <- mean(yy, na.rm=TRUE)			# media de yy
        
        numerador <- sum(abs(yy  - xx), na.rm=TRUE)	
        denominador <- sum(abs(xx - yy.media) + abs(yy - yy.media), na.rm=TRUE)
        
        indice.d[col_name] <- round(1 - (numerador / denominador), 4) # Indice de Legates & McCabe
        indice.d <- ifelse(is.nan(indice.d), NA, indice.d)
        
        indice.legates[i, col_name] <- indice.d[col_name]	
        
      }
      
      # En caso que haya más vecinas con sufientes pares que el máximo definido,
      # entonces se toman las x primeras definidas en el archivo de configuración 
      # ordenadas por el índice d de Legates.
      if( length(suficientes.pares) > reg.esp.max.vecinos ) {
        suficientes.pares <- suficientes.pares[order(indice.d, decreasing = T)]
        suficientes.pares <- suficientes.pares[1:reg.esp.max.vecinos]
        datos.nuevos <- datos.ventana[, c("central", names(suficientes.pares))]
      }
      
      for (col_name in names(suficientes.pares)) {
        
        # ------------------------------------------------------------------------------- #			
        # --- Con los datos "nuevos", realizar regresiones para cada vecino.
        # --- Hacer regresión.
        # --- En la regresión, los valores de la variable independiente corresponden
        # --- a cada estación vecina.
        # --- Los valores de la variable dependiente son los valores en la estación central.
        
        datos.regresion <- zoo::coredata(datos.nuevos[, c("central", col_name)])
        
        reg <- lm(datos.regresion[, "central"] ~
                    datos.regresion[, col_name],
                  na.action="na.exclude")					
        
        corr.este.vecino = sqrt(summary(reg)$r.squared)	# correlación para este vecino			
        
        # Si el coeficiente de correlación entre este vecino y la estación central
        # es menor que un umbral (definido en archivo de configuración) 
        # para esta ventana temporal, entonces los coeficientes
        # de regresión se definen como NA para que no se utilicen los datos
        # de ESTA estación y ventana para estimar valores en la estación central.
        
        if (is.nan(corr.este.vecino)) {
          # Por alguna razon no se puede calcular bien una regresion
          # y por lo tanto el coef de correlacion es NaN.
          # la intercepta y pendiente de la regresion tambien son incorrectas.
          coef.0[i, col_name] <- NA
          coef.1[i, col_name] <- NA
          coef.corr[i, col_name] <- NA
          
        } else {
          if (corr.este.vecino >= reg.esp.min.corr) {
            # La correlación es mayor que el umbral requerido
            coef.0[i, col_name] <- coef(reg)[1]  	# intercepcion para este vecino
            coef.1[i, col_name] <- coef(reg)[2]		# pendiente para este vecino			
            coef.corr[i, col_name] <- sqrt(summary(reg)$r.squared)
          } else {
            # La correlación de este vecino con la estación central es menor que el umbral
            coef.0[i, col_name] <- NA
            coef.1[i, col_name] <- NA
            coef.corr[i, col_name] <- NA
          }
        }
        
        # ------------------------------------------------------------------------------- #			
      }  # Fin de la iteración sobre estaciones vecinas para hacer regresión		
      
    } # Fin de rama para la cual hay suficientes pares y estaciones			
    
  } # Fin de iteración sobre cada mes/año
  
  # --- El último paso es construir una estimación del valor en la estación central
  # --- a partir de los coeficientes de regresión y las observaciones aproximadas para cada vecina,
  # --- y del índice de concordancia de Legates para cada estacion vecina.
  
  # --- Asignar un índice de mes/año a cada fila de la serie de entrada
  
  tt0 <- xts::endpoints(serie, on = "months", k = 1) 				# límites de cada mes/año (índices)
  tt1 <- as.numeric(cut(1:nrow(serie), breaks=tt0)) 		# asignar un índice de mes/año
  
  nombre.vecinos <- colnames(serie)[2:ncol(serie)]			# Nombre de estaciones vecinas
  
  a <- as.matrix(coef.0[tt1, ])  # Coeficiente a de regresión para cada vecino
  colnames(a) <- colnames(coef.0)
  b <- as.matrix(coef.1[tt1, ])  # Coeficiente b de regresión para cada vecino
  colnames(b) <- colnames(coef.1)
  d <- as.matrix(indice.legates[tt1, ])  # Indice de concordancia de Legates para cada vecino
  colnames(d) <- colnames(indice.legates)
  r <- as.matrix(coef.corr[tt1, ])
  colnames(r) <- colnames(coef.corr)
  
  # Calcular el numerador en la Ecuacion B2 de Durre et al. 2010.
  # NOTA: Aqui se usa "a" para indicar la intercepta y "b" para la pendiente.
  # En la formula de Durre los terminos son al reves.
  
  numerador <- matrix(NA, nrow=nrow(serie.aproximada), ncol=length(nombre.vecinos))
  colnames(numerador) <- nombre.vecinos
  
  for (i in 1:length(nombre.vecinos)) {		
    # i <- 1
    
    numerador[, nombre.vecinos[i]] <- (
      a[, nombre.vecinos[i]] + (b[, nombre.vecinos[i]] * serie.aproximada[, nombre.vecinos[i]])
    ) * d[, nombre.vecinos[i]]
    
  }
  
  numerador2 <- rowSums(numerador, na.rm = TRUE) # Suma de valores para cada estación vecina
  
  # Calcular el denominador en la Ecuacion B2 de Durre et al. 2010
  
  denominador <- rowSums(d, na.rm = TRUE)
  
  # Calcular el valor estimado en estación central y-sombrero(i) en Ecuacion B2
  
  estimacion <- numerador2 / denominador
  
  # Calcular residuos (en unidades geofísicas) y residuos estandarizados
  
  residuos <- serie[,"central"] - estimacion	
  
  media.residuos <- tapply(X = residuos, INDEX = tt1, FUN = mean, na.rm = TRUE)
  std.residuos <- tapply(X = residuos, INDEX = tt1, FUN = sd, na.rm = TRUE)
  
  residuo.estandar <- (residuos - media.residuos[tt1]) / std.residuos[tt1]
  
  # Armar un data.frame de salida
  
  salida <- data.frame(central = serie[, "central"],
                       estim = round(estimacion, 1),
                       resid = abs(residuos),
                       std.resid = abs(residuo.estandar))
  
  salida <- zoo::zoo(salida, order.by = zoo::index(serie))
  
  return(salida)
  
} # Fin de función RealizarRegresionesEspaciales2()
# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función RealizarCorroboracionEspacial() ----

# --- Esta función se usa como parte de los tests de consistencia espacial. 
# --- La función realiza el test de corroboracion espacial PARA TEMPERATURAS
# --- descrito en la Seccion 6b de Durre et al., 2010,
# --- "Comprehensive Automated Quality Assurance of
# --- Daily Surface Observations", J. of Applied Meteorology and Climatology 49: 1615-1633.
# --- El test se basa en el cálculo de anomalías con respecto a las medias para cada día del año.
# --- La anomalía para un día de la estación central se compara con anomalías para
# --- estaciones vecinas, usando datos para tres días (i-1, i y i+1) centrados en la fecha
# --- del valor central.
# --- Si la anomalía para el valor central difiere de TODAS las anomalias en estaciones vecinas
# --- por mas de un umbral determinado DELTA (ej., Durre et al. usan 10 grados C),
# --- entonces el test falla (es decir, las anomalias vecinas NO CORROBORAN el valor en
# --- las estación central).

# --- El test complementa el test de regresión espacial.

#RealizarCorroboracionEspacial <- function (x, min.numero.anoms.vecinos, delta = 10) {
RealizarCorroboracionEspacial <- function (x, min.numero.anoms.vecinos = NULL, delta = 5) {
  
  #    x <- anoms.zoo[598:600, ]
  #    x <- anoms.zoo[138:140, ]
  #    ancho.ventana <- 3
  #    delta <- 4
  
  x <- as.data.frame(x) # rollapply espera un data frame con los datos para la ventana
  
  centro <- ceiling(nrow(x) / 2)
  dato.central <- x[centro, "central"] 				# Anomalía para la estación central, centro de la ventana
  datos.vecinos <- as.vector(as.matrix(zoo::coredata(x[, 2:ncol(x)])))	# Anomalías para todas las estaciones vecinas
  
  # --- Verificar que haya un número mínimo de anomalías para las estaciones vecinas.
  # --- El número mínimo requerido se pasa como argumento de la función.
  
  if (is.na(dato.central) | 
      length(datos.vecinos[!is.na(datos.vecinos)]) < min.numero.anoms.vecinos) {
    
    # No hay suficientes anomalías para estaciones vecinas; el resultado del test es NA
    resultado <- NA	
    
  } else {	
    
    # Verificar si la anomalía para el valor central difiere en más que el umbral DELTA
    # con respecto a TODAS las anomalías para las estaciones vecinas.
    # Si esto ocurre, implica que las anomalias vecinas NO CORROBORAN el valor central y
    # en consecuencia el test de corroboración falla (el resultado es FALSE).
    
    tt1 <- abs(datos.vecinos - dato.central) # Valor absoluto de diferencias de anomalías		
    tt2 <- all(tt1 > delta, na.rm = TRUE)	# Todas las diferencias son mayores que DELTA
    resultado <- !tt2 # Se niega tt2 de modo que el resultado sea FALSE si el test falla
    
  } # Fin de verificación de que todas las anomalias para vecinos no sean faltantes
  
  return(resultado)
  
}  # Fin de función RealizarCorroboracionEspacial()
# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función CalcularRankingParaDiaDelAnio() ----

# --- Esta función calcula rangos de valores diarios para cada día del año (de 1 a 366).
# --- Las estadísticas se calculan dentro de una ventana temporal de un cierto ancho
# --- (en días) centrada en cada día del año.

CalcularRankingParaDiaDelAnio <- function(fechas, valores, ancho.ventana = 1, 
                                          min.cantidad.datos = 20) {
  # 1. Crear tibble con datos completos de fecha
  #    Calcular la combinacion mes-dia
  datos.completos  <- dplyr::as_tibble(data.frame(fecha = fechas, original = valores)) %>%
    tidyr::complete(fecha = base::seq.Date(min(fecha), max(fecha), by = "days")) %>%
    dplyr::mutate(mes_dia = CalcularMesDia(fecha)) %>%
    dplyr::select(fecha, mes_dia, original) %>%
    dplyr::arrange(fecha) 
  
  # 2. Agregar series desfasadas de acuerdo al ancho de la ventana
  if (ancho.ventana > 1) {
    datos.completos <- datos.completos %>% 
      AgregarLagLead(columna = "original", ancho.ventana = ancho.ventana)
  }
  
  # 3. Pasar a formado largo
  datos.completos <- datos.completos %>%
    tidyr::gather(key = serie, value = valor, -fecha, -mes_dia) %>%
    dplyr::arrange(fecha)
  
  # 4. Calcular estadisticas por dia
  estadisticas <- datos.completos %>% dplyr::group_by(mes_dia) %>% 
    # OBS: no se usa summarise (se hicieron muchas pruebas y se comprobó que con   
    # summarise no se otienen los resultados deseados!!!)
    dplyr::mutate(cantidad_datos = sum(dplyr::if_else(! is.na(valor), 1, 0)),
                  ranking = round(dplyr::percent_rank(valor) * 100, 1)) %>% 
    dplyr::filter(serie == "original") %>% dplyr::ungroup() %>%
    dplyr::select(fecha, mes_dia, valor, cantidad_datos, ranking)
  
  # 5. Eliminar datos que no contengan una cantidad minima de datos
  estadisticas <- estadisticas %>%
    dplyr::mutate(ranking = ifelse(cantidad_datos >= min.cantidad.datos, ranking, NA)) 
  
  return(estadisticas)
  
} # Fin de función CalcularRankingParaDiaDelAnio()

# ------------------------------------------------------------------------------


# -----------------------------------------------------------------------------#
# --- Definición de función CalcularMatd() ----

# --- Esta función calcula una cantidad llamada
# --- ‘minimum absolute target–neighbor difference’ o "matd.
# --- El cálculo puede usar (a) valores de lluvias
# --- en una estación central y centro de una ventana de 3 días; o
# --- (b) rankings de valores de lluvia.
# --- La función se usa para tests de corrroboración espacial para precipitación.

# --- Esta cantidad se calcula a partir de las diferencias entre el valor
# --- de precipitación (o el ranking de precipitación) siendo analizado
# --- (para la estación central) y cada precipitacion en estaciones vecinas
# --- dentro de una ventana temporal de 3 dias.
# --- Si la observacion para la estacion y día central es MAYOR que el valor vecino mas alto,
# --- o MENOR que el valor vecino mas bajo, el "matd" se define como el valor absoluto
# --- de la diferencia mas chica entre valor central y valores vecinos.
# --- Si no es asi, "matd" se define como cero (0).
# --- Ver DUrre et al. (2010).

# --- El parametro min.numero.datos.vecinos indica que deben haber como mínimo 3 vecinos
# --- con datos (esto es así solo porque estamos considerenado ventanas de 3 días)

CalcularMatd <- function(x, min.numero.datos.vecinos = 9) {
  
  #   x <- datos.vecinos3[3:5, ]
  #   x <- rankings.lluvia[3:5, ]
  
  valor.central <- x[2, "central"]
  valores.vecinos <- as.vector(x[, -1])
  
  difs.vecinos <- abs(valores.vecinos - valor.central)
  dimnames(difs.vecinos) <- NULL
  
  if (all(is.na(difs.vecinos)) |
      length(valores.vecinos[!is.na(valores.vecinos)]) < min.numero.datos.vecinos) {
    matd <- NA
  } else {		
    if ((valor.central > max(valores.vecinos, na.rm=TRUE)) |
        (valor.central < min(valores.vecinos, na.rm=TRUE))) {		
      matd <- min(difs.vecinos, na.rm=TRUE)
    } else {
      matd <- 0
    }
  }
  
  return(matd)
  
} # Fin de función CalcularMatd()
# ------------------------------------------------------------------------------

