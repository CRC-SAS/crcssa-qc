
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- Tests de Control de Calidad para datos de Estaciones Convencionales
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#




# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#
# --- GRUPO 1 DE TESTS -- TESTS DE RANGO FIJO (RF) ----
# -----------------------------------------------------------------------------#
# -----------------------------------------------------------------------------#


# -----------------------------------------------------------------------------#
# --- Definicion de Test de Rango Fijo 01 (RF01) ----

# --- Esta función examina si un vector de valores se encuentra dentro de un rango
# --- aceptado. Este rango está definido por un límite inferior (argumento "lim.inf")
# --- y un límite superior (argumento "lim.sup").

TestRangoFijo01 <- function(registros.pendientes, estacion, limites) {
  
  # Precondicion: Ningun argumento puede ser NULL
  if (is.null(registros.pendientes) || is.null(estacion) || is.null(limites)) {
    stop("Ningun argumento puede ser NULL")
  }
  
  # Tibble de resultados vacio, para retornar cuando no se pueda hacer el test
  empty_result <- tibble::tibble(omm_id = integer(), fecha = lubridate::ymd(),
                                variable_id = character(), pasa_test.RF01 = logical())
  
  # Si no hay registros pendientes se retorna solo las columnas
  if (nrow(registros.pendientes) == 0) return(empty_result)
  
  resultado.RF01 <- purrr::map_dfr(
    # Lista de variables a ser controlada por el test
    .x = base::intersect(names(limites),unique(registros.pendientes$variable_id)),
    # Se define funcion que se aplica a cada variable
    .f = function(variable_analizada) {
      limites.variable <- limites[[variable_analizada]]
      # Si la variable tiene definida la clave rangos.elevacion
      if (! is.null(limites.variable$rangos.elevacion)) {
        # entonces lim.inf y lim.sup estan definidas en forma de un rango dependiente de la variable
        limite.inferior <- as.numeric(as.character(
          cut(x = as.numeric(estacion$elev),
              # los limites inferior (0) y superior (Inf)
              # no están definidos en el yaml de configuracion
              breaks = c(0, limites.variable$rangos.elevacion, Inf),
              labels = limites.variable$lim.inf)))
        limite.superior <- as.numeric(as.character(
          cut(x = as.numeric(estacion$elev),
              # los limites inferior (0) y superior (Inf)
              # no están definidos en el yaml de configuracion
              breaks = c(0, limites.variable$rangos.elevacion, Inf),
              labels = limites.variable$lim.sup)))
      } else {
        # sino lim.inf y lim.sup se toman así como está definidos
        limite.inferior <- limites.variable$lim.inf
        limite.superior <- limites.variable$lim.sup
      }
      registros.variable <- registros.pendientes %>%
        dplyr::filter(variable_id == variable_analizada) %>%
        # la funcion ValorEnRango determina si un valor esta dentro de un rango aceptable definido
        # por un limite inferior (argumento "minimo") y un limite superior (argumento "maximo").
        # Los límites están incluidos dentro del rango permitido (o sea, son  considerados validos).
        dplyr::mutate(pasa_test.RF01 = ValorEnRango(valor, limite.inferior, limite.superior)) %>%
        dplyr::select(omm_id, fecha, variable_id, pasa_test.RF01)
      return(registros.variable)
    })
  
  return (resultado.RF01)
} # Fin de funcion test_rango_fijo_01()
# ------------------------------------------------------------------------------