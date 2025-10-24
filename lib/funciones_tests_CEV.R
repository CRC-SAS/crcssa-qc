
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- Tests de Control de Calidad para datos de Estaciones Convencionales
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#




# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- GRUPO 4 DE TESTS -- TESTS DE CONSISTENCIA ENTRE VARIABLES (CEV)
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#


# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistenia Entre Variable 01 (CEV01) ----

# --- Test 01 de consistencia entre tmin, tmed y tmax 

TestConsistenciaEntreVariables01 <- function(registros.pendientes) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(registros.pendientes)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CEV01 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Aquí se evalua el test,
  resultado.CEV01 <- registros.pendientes %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("tmax", "tmed", "tmin")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::mutate(pasa_test.CEV01 = dplyr::case_when(
      !is.na(tmin) & !is.na(tmed) & !is.na(tmax) ~ tmin <= tmed & tmed <= tmax,
       is.na(tmin) & !is.na(tmed) & !is.na(tmax) ~ tmed <= tmax,
      !is.na(tmin) &  is.na(tmed) & !is.na(tmax) ~ tmin <= tmax,
      !is.na(tmin) & !is.na(tmed) &  is.na(tmax) ~ tmin <= tmed,
      TRUE ~ NA
    )) %>%
    tidyr::gather(variable_id, valor, tmax:tmin) %>% 
    dplyr::arrange(fecha) %>%
    dplyr::mutate(pasa_test.CEV01 = ifelse(is.na(valor), NA, pasa_test.CEV01)) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CEV01)
  
  return(resultado.CEV01)
  
} # Fin de TestConsistenciaEntreVariables01()

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Entre Variable 02 (CEV02) ----

# --- Test 02 de consistencia entre tmed y promedio de tmax y tmin 

TestConsistenciaEntreVariables02 <- function(registros.pendientes, 
                                             percentil.tolerancia, registros.historicos) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(registros.pendientes) || 
      is.null(percentil.tolerancia) || is.null(registros.historicos)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CEV02 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Calculo la siguiente dierencia: d = tmed - [(tmax + tmin) / 2]
  diff.historica <- registros.historicos %>%
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("tmax", "tmed", "tmin")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::filter(!is.na(tmed)) %>% # si tmed es NA el registro no sirve
    dplyr::mutate(diferencia = abs(tmed - ((tmax + tmin) / 2)))
  
  # Si no hay datos para seguir el analisis se retorna solo las columnas
  if (nrow(diff.historica) == 0) return(empty_result)
  
  # Caluclar tolerancia en base al percentil definido en el archivo de configuracion
  tolerancia <- as.numeric(quantile(x = dplyr::pull(diff.historica, diferencia),
                                    probs = percentil.tolerancia, na.rm = TRUE))
  
  # Aquí se evalua el test,
  # --- Un valor x pasa el test si: tmed - [(tmax + tmin) / 2] <= tolerancia
  resultado.CEV02 <- registros.pendientes %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("tmax", "tmed", "tmin")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::mutate(pasa_test.CEV02 = abs(tmed - ((tmax + tmin) / 2)) <= tolerancia) %>%
    tidyr::gather(variable_id, valor, tmax:tmin) %>% 
    dplyr::arrange(fecha) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CEV02)
  
  return(resultado.CEV02)
  
} # Fin de TestConsistenciaEntreVariables02()

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Entre Variable 03 (CEV03) ----

# --- Test 03 de consistencia entre tmin(i-1), tmax(i), tmin(i+1)

TestConsistenciaEntreVariables03 <- function(registros.pendientes) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(registros.pendientes)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CEV03 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Aquí se evalua el test,
  resultado.CEV03 <- registros.pendientes %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("tmax", "tmin")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    AgregarLagLead(columna = "tmin", ancho.ventana = 3) %>%
    dplyr::mutate(pasa_test.CEV03 = ifelse(!is.na(tmin_lag_1) & !is.na(tmax) & !is.na(tmin_lead_1),
                                           (tmax >= tmin_lag_1) | (tmax >= tmin_lead_1), NA)) %>%
    tidyr::gather(variable_id, valor, tmax, tmin) %>% 
    # Como el test solo considera a tmax, tmin va siempre como NA
    dplyr::mutate(pasa_test.CEV03 = ifelse(variable_id == "tmin", NA, pasa_test.CEV03)) %>%
    dplyr::arrange(fecha) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CEV03)
  
  return(resultado.CEV03)
  
} # Fin de TestConsistenciaEntreVariables03()

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Entre Variable 04 (CEV04) ----

# --- Test 04 de consistencia entre tmax(i-1), tmin(i), tmax(i+1)

TestConsistenciaEntreVariables04 <- function(registros.pendientes) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(registros.pendientes)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CEV04 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Aquí se evalua el test,
  resultado.CEV04 <- registros.pendientes %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("tmax", "tmin")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    AgregarLagLead(columna = "tmax", ancho.ventana = 3) %>%
    dplyr::mutate(pasa_test.CEV04 = ifelse(!is.na(tmax_lag_1) & !is.na(tmin) & !is.na(tmax_lead_1),
                                           (tmin <= tmax_lag_1) | (tmin <= tmax_lead_1), NA)) %>%
    tidyr::gather(variable_id, valor, tmax, tmin) %>% 
    # Como el test solo considera a tmin, tmax va siempre como NA
    dplyr::mutate(pasa_test.CEV04 = ifelse(variable_id == "tmax", NA, pasa_test.CEV04)) %>%
    dplyr::arrange(fecha) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CEV04)
  
  return(resultado.CEV04)
  
} # Fin de TestConsistenciaEntreVariables04()

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Entre Variable 05 (CEV05) ----

# --- Test 05 de consistencia entre temperatura de rocío y tmed

TestConsistenciaEntreVariables05 <- function(registros.pendientes) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(registros.pendientes)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CEV05 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Aquí se evalua el test,
  resultado.CEV05 <- registros.pendientes %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("td", "tmed")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::mutate(pasa_test.CEV05 = (td <= tmed)) %>%
    tidyr::gather(variable_id, valor, td, tmed) %>% 
    dplyr::arrange(fecha) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CEV05)
  
  return(resultado.CEV05)
  
} # Fin de TestConsistenciaEntreVariables05()

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Entre Variable 06 (CEV06) ----

# --- Test 06 de consistencia entre pres_est y pres_nm

TestConsistenciaEntreVariables06 <- function(registros.pendientes) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(registros.pendientes)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CEV06 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Aquí se evalua el test,
  resultado.CEV06 <- registros.pendientes %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("pres_est", "pres_nm")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::mutate(pasa_test.CEV06 = pres_est < pres_nm) %>%
    tidyr::gather(variable_id, valor, pres_est, pres_nm) %>% 
    dplyr::arrange(fecha) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CEV06)
  
  return(resultado.CEV06)
  
} # Fin de TestConsistenciaEntreVariables06()

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Entre Variable 07 (CEV07) ----

# --- Test 07 de consistencia entre velocidad máxima y media de viento 
# --- Velocidad media diaria debe ser <= velocidad máxima diaria.
# --- Si las dos velocidades son iguales a cero, entonces el test no falla.

TestConsistenciaEntreVariables07 <- function(registros.pendientes) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(registros.pendientes)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CEV07 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Aquí se evalua el test,
  resultado.CEV07 <- registros.pendientes %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("vmax_f", "vmed")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::mutate(pasa_test.CEV07 = (vmax_f > vmed) | (vmax_f == 0 & vmed == 0)) %>%
    tidyr::gather(variable_id, valor, vmax_f, vmed) %>% 
    dplyr::arrange(fecha) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CEV07)
  
  return(resultado.CEV07)
  
} # Fin de TestConsistenciaEntreVariables07()

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Entre Variable 08 (CEV08) ----

# --- Por convención, dirección de viento = 0 es calma; el viento norte se indica como "36".
# --- Si hay calma (indicada por la dirección media del viento igual a 0),
# --- la velocidad máxima del viento debe ser 0.
# --- Si la velocidad máxima diaria del viento es > 0,
# --- la dirección media del viento debe ser > 0 (ie, no puede indicar "calma").

TestConsistenciaEntreVariables08 <- function(registros.pendientes) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(registros.pendientes)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CEV08 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Aquí se evalua el test,
  resultado.CEV08 <- registros.pendientes %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("vmax_d", "vmax_f")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::mutate(pasa_test.CEV08 = (vmax_d > 0 & vmax_f > 0) | (vmax_d == 0 & vmax_f == 0)) %>%
    tidyr::gather(variable_id, valor, vmax_d, vmax_f) %>% 
    dplyr::arrange(fecha) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CEV08)
  
  return(resultado.CEV08)
  
} # Fin de TestConsistenciaEntreVariables08()

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Entre Variable 09 (CEV09) ----

# --- Test 09 de consistencia entre nubosidad y precipitación
# --- Si un día se registra precipitación (prcp > 0.01 mm) y la nubosidad es 0 (despejado)
# --- entonces puede haber un posible error en alguna de las dos variables.

TestConsistenciaEntreVariables09 <- function(registros.pendientes, umbral.dia.lluvioso) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(registros.pendientes) || is.null(umbral.dia.lluvioso)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CEV09 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Aquí se evalua el test,
  resultado.CEV09 <- registros.pendientes %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("prcp", "nub")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::mutate(pasa_test.CEV09 = ifelse(!is.na(prcp) & !is.na(nub), !(prcp > umbral.dia.lluvioso & nub == 0), NA)) %>%
    tidyr::gather(variable_id, valor, prcp, nub) %>% 
    dplyr::arrange(fecha) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CEV09)
  
  return(resultado.CEV09)
  
} # Fin de TestConsistenciaEntreVariables09()

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Entre Variable 10 (CEV10) ----

# --- Test 10 de consistencia entre nubosidad y heliofanía
# --- Si un día registra mas de 0 horas de sol y la nubosidad es 8 (totalmente cubierto),
# --- entonces puede haber un posible error en alguna de las dos variables.
# --- NOTA: Quizás se pueda usar un umbral > 0 de horas de sol
# --- (por ej., heliofanía > 1 hora). Esto eliminaría días registrados como
# --- "totalmente cubiertos" pero con una duración de horas de sol baja (ej., < 1 hora).

TestConsistenciaEntreVariables10 <- function(registros.pendientes) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(registros.pendientes)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CEV10 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Aquí se evalua el test,
  resultado.CEV10 <- registros.pendientes %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("helio", "nub")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::mutate(pasa_test.CEV10 = ifelse(!is.na(helio) & !is.na(nub), !(helio > 0 & nub == 8), NA)) %>%
    tidyr::gather(variable_id, valor, helio, nub) %>% 
    dplyr::arrange(fecha) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CEV10)
  
  return(resultado.CEV10)
  
} # Fin de TestConsistenciaEntreVariables10()

# ------------------------------------------------------------------------------

# -----------------------------------------------------------------------------#
# --- Definicion de Test de Consistencia Entre Variable 11 (CEV11) ----

# --- Test 11 de consistencia entre tmax y tmin (amplitud térmica diaria)
# --- Este test implementa los filtros 2.1 y 2.2 de INTA Clima y Agua (Argentina).
# --- (a) Tmax debe ser > Tmin (INTA filtro 2.1)
# --- (b) (Tmax - Tmin) debe estar en rango [0.01 - 30.00 grados C] (INTA filtro 2.2)

TestConsistenciaEntreVariables11 <- function(registros.pendientes) {
  
  # Precondicion: Argumentos no pueden ser NULL
  if (is.null(registros.pendientes)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.CEV11 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  # Aquí se evalua el test,
  resultado.CEV11 <- registros.pendientes %>% 
    dplyr::select(omm_id, fecha, variable_id, valor) %>%
    dplyr::filter(variable_id %in% c("tmax", "tmin")) %>%
    tidyr::spread(key = variable_id, value = valor) %>%
    dplyr::mutate(pasa_test.CEV11 = (tmax > tmin & 
                                       (tmax - tmin >= 0.01 & tmax - tmin <= 30))) %>%
    tidyr::gather(variable_id, valor, tmax, tmin) %>% 
    dplyr::arrange(fecha) %>%
    dplyr::select(omm_id, fecha, variable_id, pasa_test.CEV11)
  
  return(resultado.CEV11)
  
} # Fin de TestConsistenciaEntreVariables11()

# ------------------------------------------------------------------------------
