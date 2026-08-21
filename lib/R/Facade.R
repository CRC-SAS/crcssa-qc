require(R6)
require(dplyr)
require(dbplyr)
require(rlang)
require(pool)

Facade <- R6Class("Facade",
	private = list(
	  conn    = NULL,
	  filtrar = function(registros, filtros) {
	    for (col.name in names(filtros)) {
	      if (! is.null(filtros[[col.name]]) && (length(filtros[[col.name]]) > 0)) {
	        field.name <- rlang::sym(col.name)
	        if (length(filtros[[col.name]]) > 1) {
	          field.values <- filtros[[col.name]]
	          registros    <- registros %>% dplyr::filter(!!field.name %in% field.values)
	        } else {
	          field.value <- filtros[[col.name]]
	          registros   <- registros %>% dplyr::filter(!!field.name == field.value)
	        }
	      }
	    }
	    return (registros)
	  }
	),
	public = list(
	  getConnection = function() {
	    if (inherits(private$conn, "Pool"))
	      return (pool::poolCheckout(private$conn))
	    return (private$conn)
	  },
	  setConnection = function(conn) {
	    private$conn <- conn
	  },
	  releaseConnection = function(conn) {
	    if (inherits(private$conn, "Pool"))
	      pool::poolReturn(conn)
	  },
	  executeRawSelectStatement = function(conn, query, parameters, ...) {
	    res.query <- DBI::dbSendStatement(conn, query)
	    if (!missing(parameters))
	      DBI::dbBind(res.query, parameters)
	    resultados <- DBI::dbFetch(res.query, ...)
	    DBI::dbClearResult(res.query)
	    return (resultados)
	  },
	  executeSelectStatement = function(query, parameters, ...) {
	    conn <- self$getConnection()
	    resp <- self$executeRawSelectStatement(conn, query, parameters, ...)
	    self$releaseConnection(conn)
	    return (resp)
	  },
	  executeRawStatement = function(conn, query, parameters) {
	    res.query <- DBI::dbSendStatement(conn, query)
	    if (!missing(parameters))
	      DBI::dbBind(res.query, parameters)
	    DBI::dbClearResult(res.query)
	  },
	  executeStatement = function(query, parameters) {
	    conn <- self$getConnection()
	    self$executeRawStatement(conn, query, parameters)
	    self$releaseConnection(conn)
	  }
	)
)
