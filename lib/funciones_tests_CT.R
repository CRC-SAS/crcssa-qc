
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- Tests de Control de Calidad para datos de Estaciones Convencionales
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#




# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- GRUPO 3 DE TESTS -- TESTS DE CONTINUIDAD TEMPORAL (CT)
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#


# -----------------------------------------------------------------------------#
# --- Definicion de Test de Continuidad Temporal 01 (CT01) ----

# --- Esta función examina si un mismo valor se repite consecutivamente muchas veces
# --- para la misma variable. Estos tests son a veces llamados "flatliners".

TestContinuidadTemporal01 <- function(registros.pendientes, umbral.dia.lluvioso,
                                      max.repetidos, registros.historicos) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) || is.null(umbral.dia.lluvioso) || 
      is.null(max.repetidos) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CT01 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  resultado.CT01 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test
    .x = base::intersect(names(max.repetidos),unique(registros.pendientes$variable_id)),
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      
      # Se agregan días a los registros pendientes (días previos al 1er reg pendiente), 
      # la cantidad de días agregados es igual al máximo de días repetidos permitido, 
      # para así detectar secuencias de repetidos que terminan el primer día pendiente!!
      dias.a.agregar <- abs(max.repetidos[[variable_analizada]]) 
      registros.pendientes.1 <- registros.pendientes %>% 
        AgregarNdias(del_tibble = registros.historicos, n_dias = dias.a.agregar, lugar = "solo.al.inicio")
      
      registros.variable <- registros.pendientes.1 %>%
        dplyr::filter(variable_id == variable_analizada) %>%
        # aqui se verifica si cada registro pasa o no el test
        dplyr::mutate(
          pasa_test.CT01 = DetectarValoresMuyRepetidos(fecha = fecha, valor = valor, 
                                                       max.repetidos = max.repetidos[[variable_analizada]])) %>%
        # con prcp se da un caso particular, 
        # si llovio menos de umbral.dia.lluvioso, entonces pasa_test.CT01 debe ser NA
        dplyr::mutate(
          pasa_test.CT01 = dplyr::if_else(variable_id == "prcp" & valor <= umbral.dia.lluvioso, 
                                          NA, pasa_test.CT01)) %>%
        dplyr::mutate(pasa_test.CT01 = dplyr::if_else(is.na(valor), NA, pasa_test.CT01)) %>%
        dplyr::filter(fecha >= min(registros.pendientes$fecha)) %>% # excluye hist
        dplyr::select(omm_id, fecha, variable_id, pasa_test.CT01)
      
      return(registros.variable)
    })
  
  return(resultado.CT01)
} # Fin de test_continuidad_temporal_01()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Continuidad Temporal 02 (CT02) - SOLO PARA PRECIPITACION ----

# --- Este test identifica secuencias muy largas de días secos
# --- (con precipitación diaria < 0.1 mm).
# --- Para definir secuencias secas "muy largas" se calcula un percentil alto (ej., 99%)
# --- para el largo de las secuencias secas que comienzan en cada mes.

TestContinuidadTemporal02 <- function(registros.pendientes, umbral.dia.lluvioso, 
                                      percentil.sec.larga, registros.historicos) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) || is.null(umbral.dia.lluvioso) ||
      is.null(percentil.sec.larga) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CT02 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Se obtiene la precipitación histórica
  prcp.hist <- registros.historicos %>%
    dplyr::filter(variable_id == "prcp") 
  
  # Si no hay datos para seguir el analisis se retorna solo las columnas
  if (nrow(prcp.hist) == 0) return(empty_result)
  
  resultado.CT02 <- registros.pendientes %>%
    dplyr::filter(variable_id == "prcp") %>% 
    # aqui se verifica si cada registro pasa o no el test
    dplyr::mutate(pasa_test.CT02 = DetectarSecuenciasMuyLargas(fecha = fecha, valor = valor,
                                                               fecha.hist = dplyr::pull(prcp.hist, fecha), 
                                                               valor.hist = dplyr::pull(prcp.hist, valor), 
                                                               percentil.sec.larga = percentil.sec.larga,
                                                               umbral.agrupador = umbral.dia.lluvioso,
                                                               grupo.objetivo = "menor.igual.umbral")) %>%
    dplyr::mutate(pasa_test.CT02 = dplyr::if_else(is.na(valor), NA, pasa_test.CT02)) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CT02)
  
  
  return(resultado.CT02)
} # Fin de test_continuidad_temporal_02()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Continuidad Temporal 03 (CT03) ----

# --- Este test identifica SALTOS o discontinuidades extremas 
# --- entre valores de una variable para días consecutivos.
# --- Primero se calcula la primera diferencia de valores diarios para la variable examinada
# --- (o sea, primera diferencia = valor(i) - valor(i-1)).
# --- Se calculan percentiles (ej, 95, 99, 99.5) del valor ABSOLUTO
# --- de las diferencias, que se usan como umbral para definir saltos extremos.
# --- Si el valor absoluto de un salto (o sea, una diferencia positiva o negativa)
# --- es mayor que el percentil usado como umbral, se identifica a ese salto como extremo.

TestContinuidadTemporal03 <- function(registros.pendientes,  
                                      percentil.max.salto, registros.historicos) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) ||   
      is.null(percentil.max.salto) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CT03 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  resultado.CT03 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test
    .x = base::intersect(names(percentil.max.salto),unique(registros.pendientes$variable_id)),
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      
      # Las diferencias se computan a partir de los datos históricos
      diferencias <- registros.historicos %>% 
        dplyr::filter(variable_id == variable_analizada) %>%
        dplyr::mutate(diferencia = diff(zoo::as.zoo(valor), lag=1, na.pad=TRUE))
      
      # Si no hay datos para seguir el analisis se retorna solo las columnas
      if (nrow(diferencias) == 0) return(empty_result)
      
      # Calcular estadísticas diarias		
      salto.maximo <- as.numeric(quantile(x = abs(dplyr::pull(diferencias, diferencia)),
                                          probs = percentil.max.salto[[variable_analizada]], 
                                          na.rm = TRUE))
      
      # Se agrega un día a los registros pendientes (el día previo al 1er reg pendiente)
      registros.pendientes.1 <- registros.pendientes %>% 
        AgregarNdias(del_tibble = registros.historicos, n_dias = 1, lugar = "solo.al.inicio")
      
      # Aquí se evalua el test,
      # --- Un valor x pasa el test si salto <= salto.maximo
      registros.variable <- registros.pendientes.1 %>%
        dplyr::filter(variable_id == variable_analizada) %>%
        AgregarLagLead("fecha", 3) %>%  dplyr::select(-fecha_lead_1) %>% 
        AgregarLagLead("valor", 3) %>%  dplyr::select(-valor_lead_1) %>% 
        dplyr::select(omm_id, fecha_lag_1, fecha, variable_id, valor_lag_1, valor) %>%
        dplyr::mutate(pasa_test.CT03 = (abs(valor - valor_lag_1) <= salto.maximo)) %>%
        # se verifica que los días analizados sean consecutivos
        dplyr::mutate(pasa_test.CT03 = dplyr::if_else(fecha - fecha_lag_1 == 1, pasa_test.CT03, NA)) %>%
        # en este punto es necesario excluir los datos historicos incluidos en el análisis
        dplyr::filter(fecha >= min(registros.pendientes$fecha)) 
      # --- Se deben marcar como false los dos registros, el analizado, y el anterior!!
      fechas_a_marcar_como_false <- registros.variable %>% 
        dplyr::filter(pasa_test.CT03 == FALSE) %>% 
        dplyr::pull(fecha_lag_1)
      registros.variable <- registros.variable %>%
        dplyr::mutate(pasa_test.CT03 = ifelse(fecha %in% fechas_a_marcar_como_false, F, pasa_test.CT03)) %>%
        dplyr::select(omm_id, fecha, variable_id, pasa_test.CT03)
      
      return(registros.variable)
    })
  
  return(resultado.CT03)
} # Fin de test_continuidad_temporal_03()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Continuidad Temporal 04 (CT04) ----

# Esta función detecta picos (spikes o bleeps).
# --- Este test identifica PICOS ("spikes" o "bleeps") cortos (1 día) en los valores
# --- de una variable determinada.
# --- Un pico se identifica como un valor para el día i muy diferente de los valores
# --- para los dos días circundantes (i-1 e i+1).
# --- En el test se calculan los valores absolutos de dos diferencias:
# ---- (a) valor(i) - valor (i-1), y
# ---- (b) valor(i+1) - valor (i).
# --- Si LAS DOS diferencias (sus valores absolutos) son mayores
# --- que un percentil elegido como umbral,
# --- se considera que el valor para el día i es un pico extremo.

TestContinuidadTemporal04 <- function(registros.pendientes,  
                                      percentil.max.pico, registros.historicos) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) ||   
      is.null(percentil.max.pico) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CT04 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  resultado.CT04 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test
    .x = base::intersect(names(percentil.max.pico),unique(registros.pendientes$variable_id)),
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      
      # Las diferenciass se computan a partir de los datos históricos
      diferencias <- registros.historicos %>% 
        dplyr::filter(variable_id == variable_analizada) %>%
        dplyr::mutate(diferencia = diff(zoo::as.zoo(valor), lag=1, na.pad=TRUE))
      
      # Si no hay datos para seguir el analisis se retorna solo las columnas
      if (nrow(diferencias) == 0) return(empty_result)
      
      # Calcular estadísticas diarias		
      pico.maximo <- as.numeric(quantile(x = abs(dplyr::pull(diferencias, diferencia)),
                                         probs = percentil.max.pico[[variable_analizada]], 
                                         na.rm = TRUE))
      
      # Se agrega un día a los registros pendientes (el día previo al 1er reg pendiente,
      # y posterior al último reg pendiente). 
      # Si no se incluye el día posterior al último pendiente, no pasa nada. Esto debido
      # a que el último día pendiente será incluído entre lo previos de la siguiente 
      # ejecución de los tests de control de calidad. Pero se recomienda incluirlo!!
      registros.pendientes.1 <- registros.pendientes %>% 
        AgregarNdias(del_tibble = registros.historicos, n_dias = 1)
      
      # Aquí se evalua el test,
      # --- Un valor x pasa el test si:
      # --- valor(i) - valor(i-1) <= pico.maximo, y
      # --- valor(i+1) - valor(i) <= pico.maximo
      registros.variable <- registros.pendientes.1 %>%
        dplyr::filter(variable_id == variable_analizada) %>%
        AgregarLagLead("valor", 3) %>% AgregarLagLead("fecha", 3) %>%
        dplyr::select(omm_id, fecha_lag_1, fecha, fecha_lead_1, 
                      variable_id, valor_lag_1, valor, valor_lead_1) %>%
        dplyr::mutate(pasa_test.fecha = ( fecha - fecha_lag_1 == 1 & 
                                          fecha_lead_1 - fecha == 1) ) %>%
        dplyr::mutate(pasa_test.CT04 = !( abs(valor - valor_lag_1) > pico.maximo &
                                          abs(valor_lead_1 - valor) > pico.maximo) ) %>%
        dplyr::mutate(pasa_test.CT04 = dplyr::if_else(pasa_test.fecha, pasa_test.CT04, NA)) %>%
        # en este punto es necesario excluir los datos historicos incluidos en el análisis
        dplyr::filter(fecha >= min(registros.pendientes$fecha) & fecha <= max(registros.pendientes$fecha)) %>%
        dplyr::select(omm_id, fecha, variable_id, pasa_test.CT04)
      
      return(registros.variable)
    })
  
  return(resultado.CT04)
} # Fin de test_continuidad_temporal_04()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Continuidad Temporal 05 (CT05) ----

# --- Este test identifica PICOS EXTREMOS ("bleeps" o "spikes") cortos en
# --- los valores de una variable determinada.
# --- Un pico se identifica como un valor que es mayor o menor que los dos
# --- valores adyacentes. Por ejemplo:
# ---   valor_T-1 < valor_T > valor_T+1 (pico positivo) o
# ---   valor_T-1 > valor_T < valor_T+1 (pico negativo).
# --- Se seleccionan picos de duracion igual a UN SOLO registro porque este
# --- tipo de outliers son muy frecuentes en datos sub-diarios de estaciones
# --- automaticas (ver: Fiebrich et al. 2010,
# --- J. OF ATMOSPHERIC AND OCEANIC TECHNOLOGY,27, 1565-1582).
#
# Para decidir si el registro para la fecha T puede ser un outlier
# el test calcula (1) un estimador resistente de tendencia central (la mediana)
# y (2) un estimador resistente de dispersion (MAD) usando todos los valores
# dentro de una ventana de ancho N centrada en el registro para la fecha T 
# (excluyendo el valor central).
# N debe ser impar. de modo que la ventana vaya desde T-floor(N/2) a T + floor(N/2).
# Por ejemplo, si el ancho de la ventana es 3, se calcula la mediana y
# MAD para las fechasT-1, T y T+1.
# Luego se calcula el valor absoluto de la diferencia entre el valor para
# la fecha T y la mediana de todos los valores en la ventana.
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
#

# --- OBS:
# --- Para este test no es suficiente usar los registros históricos (registros anteriores 
# --- al primer pendiente) y los registros pendientes de la estación. Por la ventana que
# --- maneja el test, es necesario usar todos los registros de la estación analizada, la 
# --- idea es que siempre haya al menos ventana/2 días más, tanto antes como despues de 
# --- los registros pendientes. Lo que implica la utilización de datos del CRC para los 
# --- cuales aún se permiten modificaciones!!

TestContinuidadTemporal05 <- function(registros.pendientes, parametros, 
                                      ancho.ventana, registros.completos) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) || is.null(parametros) || 
      is.null(ancho.ventana) || is.null(registros.completos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CT05 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  resultado.CT05 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test
    .x = base::intersect(names(parametros),unique(registros.pendientes$variable_id)),
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      
      # Se agregan días a los registros pendientes (días previos al 1er reg pendiente)	     
      dias.a.agregar <- abs(ancho.ventana %/% 2)	
      registros.pendientes.1 <- registros.pendientes %>% 	
        AgregarNdias(del_tibble = registros.completos, n_dias = dias.a.agregar)
      
      # Se calcula la posición central de la ventana,
      # porque no se debe usar para calcular la mediana y el mad
      central.index <- ancho.ventana%/%2+1
      min.noNAs     <- floor((ancho.ventana-1)*0.8)
      
      # Aquí se evalua el test,
      resultado.test <- registros.pendientes.1 %>%
        dplyr::select(omm_id, fecha, variable_id, valor) %>%
        dplyr::filter(variable_id == variable_analizada) %>%
        # Se completan los posibles días faltantes
        tidyr::complete(fecha = base::seq.Date(min(fecha), max(fecha), by = "days")) %>%
        # Se identifica si es valor del día es pico o no
        dplyr::mutate(
          valor.ant = xts::lag.xts(valor, k = 1, na.pad = TRUE),
          valor.sig = xts::lag.xts(valor, k = -1, na.pad = TRUE),
          es.pico = ((valor.ant < valor & valor.sig < valor) | (valor.ant > valor & valor.sig > valor))
        ) %>% dplyr::select(fecha, omm_id, variable_id, valor.ant, valor, valor.sig, es.pico) %>%
        # Se calculan la mediana y el mad para cada día
        dplyr::mutate(
          med.ventana = zoo::rollapply(data = valor, width = ancho.ventana,
                                       FUN = function(x) {
                                         x[central.index] <- NA
                                         cant.noNAs <- sum(!is.na(x))
                                         med.ventana <- ifelse(cant.noNAs >= min.noNAs, stats::median(x, na.rm = T), NA)
                                         return (med.ventana)
                                       },
                                       fill = NA, align = "center"),
          mad.ventana = zoo::rollapply(data = valor, width = ancho.ventana,
                                       FUN = function(x) {
                                         x[central.index] <- NA
                                         cant.noNAs <- sum(!is.na(x))
                                         mad.ventana <- ifelse(cant.noNAs >= min.noNAs, stats::mad(x, na.rm = T), NA)
                                         return (mad.ventana)
                                       },
                                       fill = NA, align = "center")
        ) %>%
        # Cuando no se pudo determinar si un día es pico o no, med.ventana y mad.ventana deben ser NAs
        dplyr::mutate(
          med.ventana = ifelse(is.na(es.pico), NA, med.ventana),
          mad.ventana = ifelse(is.na(es.pico), NA, mad.ventana)
        ) %>%
        # Se verifica si el valor del día pasa o no el test
        dplyr::mutate(
          val.menos.mediana = valor - med.ventana,
          umbral.calc = mad.ventana * parametros[[variable_analizada]]$factor.mad,
          umbral.minimo = parametros[[variable_analizada]]$umbral.minimo,
          umbral.final = pmax(umbral.calc, umbral.minimo),
          #
          pasa_test.CT05 = ifelse((es.pico == TRUE) & (abs(val.menos.mediana) > umbral.final), F, T)
        ) %>%
        # Como leemos todos los datos, ahora se filtra para devolver solo pendientes
        # en este punto es necesario excluir los datos historicos incluidos en el análisis
        dplyr::filter(fecha >= min(registros.pendientes$fecha) & fecha <= max(registros.pendientes$fecha)) %>%
        dplyr::select(omm_id, fecha, variable_id, pasa_test.CT05)
      
      # Como los registros faltantes fueron agregados, deben se excluídos nuevamente
      registros.variable <- registros.pendientes %>%
        dplyr::filter(variable_id == variable_analizada) %>%
        dplyr::left_join(resultado.test, by = c("omm_id", "fecha", "variable_id")) %>%
        dplyr::select(omm_id, fecha, variable_id, pasa_test.CT05)
      
      return(registros.variable)
      
      
    })
  
  return(resultado.CT05)
} # Fin de test_continuidad_temporal_05()
# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Continuidad Temporal 06 (CT06) ----

# --- Este test identifica animalias mediante el test de Twitter

# --- Este control (CT06) identifica valores sospechosos en series a las cuales 
# --- se les ha removido tanto una estimación de variaciones estacionales o cíclicas 
# --- como una tendencia de baja frecuencia. El control utiliza el paquete anomalize 
# --- del lenguaje R (ver https://cran.r-project.org/package=anomalize).

# --- El primer paso en el control es la descomposición de la serie temporal de la 
# --- variable de interés. La serie observada se descompone en tres componentes 
# --- aditivos: (i) un componente cíclico o estacional, (ii) una tendencia de baja 
# --- frecuencia y (iii) un remanente que es la serie que se utiliza para detectar 
# --- valores sospechosos. La suma de los tres componentes produce la serie observada 
# --- original. El control utiliza el método STL para la descomposición estacional 
# --- (Cleveland et al., 1990). Una ventaja del STL es que la variabilidad cíclica puede 
# --- incluir varias escalas temporales (por ejemplo, variaciones semanales o un ciclo 
# --- anual). Además, la estimación mediante STL es resistente a la presencia de valores 
# --- inusuales o extremos. Alternativamente, el paquete anomalize permite utilizar otros 
# --- métodos para obtener una serie remanente (por ejemplo, un método desarrollado por 
# --- Twitter basado en el cálculo de la mediana de una ventana temporal móvil; 
# --- ver documentación del paquete para más detalles). El método de Twitter no está
# --- siendo utilizado actualmente.

# --- El segundo paso involucra la detección de valores sospechosos o inusuales en la 
# --- serie remanente (es decir, una vez removidos los componentes periódicos y de baja 
# --- frecuencia). Nuevamente, el paquete anomalize ofrece varios métodos. En este 
# --- control se utiliza el método llamado GESD, una implementación iterativa del test 
# --- Generalized Extreme Studentized Deviate (Lau, 2015), que evalúa posibles anomalías 
# --- progresivamente: las desviaciones más grandes son eliminadas paulatinamente y se 
# --- recalculan valores críticos para el test que se reducen a medida que se eliminan 
# --- los desvíos grandes. Por su naturaleza iterativa este método requiere más esfuerzo 
# --- computacional, pero su mayor ventaja es que es resistente a la influencia de valores 
# --- muy extremos. El método GESD se utiliza para todas las variables a las cuales se 
# --- les aplica este control.

TestContinuidadTemporal06 <- function(estacion, registros.pendientes, parametros, metodos.calculo,
                                      meses.a.agregar, min.n.datos, registros.historicos) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(estacion) || is.null(registros.pendientes) || is.null(parametros) || is.null(metodos.calculo) ||
      is.null(meses.a.agregar) || is.null(min.n.datos) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                 variable_id = character(), pasa_test.CT06 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  resultado.CT06 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test
    .x = base::intersect(names(parametros),unique(registros.pendientes$variable_id)),
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      futile.logger::flog.info(glue::glue(
        "Estacion {estacion$nombre} ({estacion$omm_id}), Test de Continuidad ",
        "Temporal 06 para \"{variable_analizada}\" -- Iniciando análisis."))
      
      # La variable esta incluida en el test.
      if (! is.null(metodos.calculo$particulares[[variable_analizada]])) {
        metodo.calculo.variable <- metodos.calculo$particulares[[variable_analizada]]
      } else {
        metodo.calculo.variable <- metodos.calculo$generales
      }
      
      # Se seleccionan los registros a ser analizados y se los prepara para el análisis!
      registros.pendientes.1 <- registros.pendientes %>% 
        # Se agregan meses a los registros pendientes (meses previos al 1er reg pendiente). 
        AgregarNmeses(del_tibble = registros.historicos, n_meses = meses.a.agregar, lugar = "solo.al.inicio") %>%
        # Se seleccionan los registros asociados a la variable 
        dplyr::filter(variable_id == variable_analizada, !is.na(valor)) %>%
        { if ( nrow(.) > 0 )
            # Se completan los posibles días faltantes (los faltantes hacen que la descomposición falle)
            tidyr::complete(data = ., 
                            fecha = base::seq.Date(min(fecha, na.rm = T), max(fecha, na.rm = T), by = "days"))
          else . }
      
      # Si no hay registros sobre los que aplicar el test no se puede continuar
      if (nrow(registros.pendientes.1) <= min.n.datos) {
        futile.logger::flog.warn(glue::glue(
          "Estacion {estacion$nombre} ({estacion$omm_id}), Test de Continuidad ",
          "Temporal 06 para \"{variable_analizada}\" -- No se cumple la ",
          "condición de días mínimmos necesarios para correr el test!"))
        return (empty_result)
      }
      
      # Finalmente, se aplica el test!
      # Se utiliza withCallingHandlers y withRestarts para capturar un error en particular
      # sin cortar el traceback de otros errores (ver: https://stackoverflow.com/a/32172793,
      # https://gist.github.com/wch/61897666937a333a36d244b194fbb7cc).
      base::withCallingHandlers({
        base::withRestarts({
          
          resultado.test <- registros.pendientes.1 %>%
            dplyr::mutate(valor.analizado = dplyr::if_else(variable_id == 'vmax_f', 
                                                           log2(ifelse(valor > 0, valor, 1)), 
                                                           valor)) %>%
            dplyr::mutate(pasa_test.CT06 = ! IdentificarOutliersConAnomalize(
              fechas = as.POSIXct(fecha), valores = valor.analizado,
              alpha = parametros[[variable_analizada]]$alpha,
              max_anoms = parametros[[variable_analizada]]$max_anoms,
              metodo.anomalias = metodo.calculo.variable$anomalias)) %>%
            # Como leemos todos los datos, ahora se filtra para devolver solo pendientes
            # en este punto es necesario excluir los datos historicos incluidos en el análisis
            dplyr::filter(fecha >= min(registros.pendientes$fecha) & fecha <= max(registros.pendientes$fecha)) %>%
            dplyr::select(omm_id, fecha, variable_id, pasa_test.CT06)
          
          # Como los registros faltantes fueron agregados, deben se excluídos nuevamente
          registros.variable <<- registros.pendientes %>%
            dplyr::filter(variable_id == variable_analizada) %>%
            dplyr::left_join(resultado.test, by = c("omm_id", "fecha", "variable_id")) %>%
            dplyr::select(omm_id, fecha, variable_id, pasa_test.CT06)
          
        }, return_empty = function() {
          registros.variable <<- empty_result
        })
      }, error = function(e) {
        # Algunas veces, stlplus::stlplus lanza este error: 
        # There is at least one subseries for which all values are missing."
        # Este error se debe a la cantidad de datos, por lo tanto se entiende como que 
        # para esta estación y variable no es posible correr el test, y es por esto 
        # que se devuelve el dataframe empty_result
        if ( stringr::str_detect(as.character(e), 'There is at least one subseries for which all values are missing') ) {
          futile.logger::flog.warn(glue::glue(
            "Estacion {estacion$nombre} ({estacion$omm_id}), Test de Continuidad Temporal 06 ",
            "para \"{variable_analizada}\" -- No hay suficientes datos para correr el test!! ",
            "Hay al menos una subserie para la que faltan todos los valores!!"))
          base::invokeRestart("return_empty")
        }
      })
      
      return(registros.variable)
    })
  
  return(resultado.CT06)
} # Fin de TestContinuidadTemporal06()
# ------------------------------------------------------------------------------
