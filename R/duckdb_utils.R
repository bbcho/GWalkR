library(DBI)

my_env <- new.env()

duckdb_connect <- function(loadIcu = getOption("GWalkR.loadIcu", TRUE), installIcu = getOption("GWalkR.installIcu", FALSE)) {
  con <- dbConnect(duckdb::duckdb(), ":memory:")
  if (loadIcu) {
    icu_loaded <- tryCatch({
      dbExecute(con, "LOAD icu")
      TRUE
    }, error = function(e) {
      FALSE
    })

    if (!icu_loaded && isTRUE(installIcu)) {
      icu_loaded <- tryCatch({
        dbExecute(con, "INSTALL icu")
        dbExecute(con, "LOAD icu")
        TRUE
      }, error = function(e) {
        warning("DuckDB ICU extension could not be installed or loaded: ", conditionMessage(e), call. = FALSE)
        FALSE
      })
    } else if (!icu_loaded) {
      warning("DuckDB ICU extension is not available. Set options(GWalkR.installIcu = TRUE) to allow runtime installation.", call. = FALSE)
    }

    if (icu_loaded) {
      dbExecute(con, "SET GLOBAL TimeZone = 'UTC'")
    }
  }
  con
}

duckdb_register_con <- function(df) {
  my_env$con <- duckdb_connect()
  DBI::dbWriteTable(my_env$con, "gwalkr_mid_table", as.data.frame(df), overwrite = FALSE)
}

duckdb_register_parquet <- function(path, columnSpecs = list(), hivePartitioning = TRUE, unionByName = FALSE) {
  my_env$con <- duckdb_connect(loadIcu = getOption("GWalkR.loadIcu", FALSE))
  registered <- FALSE
  on.exit({
    if (!registered) {
      duckdb_unregister_con()
    }
  }, add = TRUE)

  source <- describe_parquet_source(my_env$con, path, hivePartitioning, unionByName)
  view_sql <- build_parquet_view_sql(my_env$con, source$schema, source$readExpr)
  DBI::dbExecute(my_env$con, view_sql)
  registered <- TRUE

  list(
    rawFields = raw_fields_from_duckdb_schema(source$schema, columnSpecs),
    fieldMetas = field_metas_from_duckdb_schema(source$schema)
  )
}

duckdb_unregister_con <- function(df) {
  if (!is.null(my_env$con)) {
    dbDisconnect(my_env$con)
    my_env$con <- NULL  # Set to NULL after disconnecting
  }
}

duckdb_get_field_meta <- function() {
  if (exists("con", envir = my_env)) {
    result <- dbGetQuery(my_env$con, 'SELECT * FROM gwalkr_mid_table LIMIT 1')
    if (nrow(result) > 0) {
      return(get_data_meta_type(result))
    }
  } else {
    stop("Database connection not found.")
  }
}

duckdb_get_data <- function(sql) {
  if (exists("con", envir = my_env)) {
    dbGetQuery(my_env$con, sql)
  } else {
    stop("Database connection not found.")
  }
}

get_data_meta_type <- function(data) {
  meta_types <- list()

  for (key in names(data)) {
    value <- data[[key]]
    field_meta_type <- if (inherits(value, "POSIXct")) {
      if (!is.null(attr(value, "tzone"))) "datetime_tz" else "datetime"
    } else if (is.numeric(value)) {
      "number"
    } else {
      "string"
    }
    meta_types <- append(meta_types, list(list(key = key, type = field_meta_type)))
  }

  return(meta_types)
}
