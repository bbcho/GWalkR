utils::globalVariables(c(".rs.invokeShinyPaneViewer"))

KERNEL_QUERY_CACHE_SIZE <- 25L

convert_timestamps_in_df <- function(df) {
  for (colname in colnames(df)) {
    if (inherits(df[[colname]], "POSIXt")) {
      df[[colname]] <- as.numeric(as.POSIXct(df[[colname]], tz = "UTC")) * 1000
    }
  }
  return(df)
}

validate_auto_temporal_drill_options <- function(autoTemporalDrill, autoTemporalDrillMaxGroups) {
  if (!is.logical(autoTemporalDrill) || length(autoTemporalDrill) != 1 || is.na(autoTemporalDrill)) {
    stop("autoTemporalDrill must be TRUE or FALSE", call. = FALSE)
  }
  if (!is.numeric(autoTemporalDrillMaxGroups) || length(autoTemporalDrillMaxGroups) != 1 || is.na(autoTemporalDrillMaxGroups) || autoTemporalDrillMaxGroups < 1) {
    stop("autoTemporalDrillMaxGroups must be a positive number", call. = FALSE)
  }
  list(
    autoTemporalDrill = isTRUE(autoTemporalDrill),
    autoTemporalDrillMaxGroups = as.integer(autoTemporalDrillMaxGroups)
  )
}

normalize_kernel_sql <- function(sql) {
  trimws(sql)
}

new_kernel_query_cache <- function(maxEntries = KERNEL_QUERY_CACHE_SIZE) {
  cache <- new.env(parent = emptyenv())
  cache$maxEntries <- as.integer(maxEntries)
  cache$keys <- character()
  cache$values <- new.env(parent = emptyenv())
  cache
}

kernel_cache_get <- function(cache, key) {
  if (!exists(key, envir = cache$values, inherits = FALSE)) {
    return(list(hit = FALSE, value = NULL))
  }

  cache$keys <- c(setdiff(cache$keys, key), key)
  list(
    hit = TRUE,
    value = get(key, envir = cache$values, inherits = FALSE)
  )
}

kernel_cache_set <- function(cache, key, value) {
  assign(key, value, envir = cache$values)
  cache$keys <- c(setdiff(cache$keys, key), key)

  while (length(cache$keys) > cache$maxEntries) {
    oldest <- cache$keys[[1]]
    rm(list = oldest, envir = cache$values)
    cache$keys <- cache$keys[-1]
  }

  invisible(cache)
}

kernel_query_headers <- function(cacheHit, elapsedMs, rowCount, jsonBytes) {
  list(
    "X-GWalkR-Cache" = if (cacheHit) "hit" else "miss",
    "X-GWalkR-Elapsed-Ms" = as.character(as.integer(round(elapsedMs))),
    "X-GWalkR-Row-Count" = as.character(rowCount),
    "X-GWalkR-Json-Bytes" = as.character(jsonBytes)
  )
}

run_kernel_query <- function(sql, cache) {
  validation <- validate_kernel_sql(sql)
  if (!validation$ok) {
    return(list(
      status = 400L,
      content = toJSON(
        list(error = validation$message),
        auto_unbox = TRUE
      ),
      headers = list()
    ))
  }

  started <- proc.time()[["elapsed"]]
  key <- normalize_kernel_sql(sql)
  cached <- kernel_cache_get(cache, key)

  if (cached$hit) {
    res <- cached$value
  } else {
    res <- duckdb_get_data(sql)
    res <- convert_timestamps_in_df(res)
    kernel_cache_set(cache, key, res)
  }

  json <- toJSON(
    res,
    auto_unbox = TRUE
  )
  json_bytes <- nchar(json, type = "bytes")
  elapsed <- (proc.time()[["elapsed"]] - started) * 1000

  list(
    status = 200L,
    content = json,
    headers = kernel_query_headers(cached$hit, elapsed, nrow(res), json_bytes)
  )
}

make_kernel_filter_func <- function(query_cache) {
  force(query_cache)
  function(data, req) {
    query <- parseQueryString(req$QUERY_STRING)
    result <- run_kernel_query(query$sql, query_cache)

    httpResponse(
      status = result$status,
      content_type = "application/json",
      content = result$content,
      headers = result$headers
    )
  }
}

gwalkr_kernel_app <- function(register_source, lang, dark, visConfig, toolbarExclude, autoTemporalDrill = TRUE, autoTemporalDrillMaxGroups = 1000L) {
  cat("GWalkR kernel mode initialized...\n")
  cat("Note: The console is unavailable while running a Shiny app. You can stop the app to use the console.\n")
  auto_temporal_options <- validate_auto_temporal_drill_options(autoTemporalDrill, autoTemporalDrillMaxGroups)

  app_options <- if (exists(".rs.invokeShinyPaneViewer")) {
    c(launch.browser = .rs.invokeShinyPaneViewer)
  } else {
    list()
  }

  app <- shinyApp(
    ui = fluidPage(
      shinycssloaders::withSpinner(
        gwalkrOutput("gwalkr_kernel"),
        proxy.height="400px"
      )
    ),

    server = function(input, output, session) {
      query_cache <- new_kernel_query_cache()

      path <- session$registerDataObj(
        "GWALKR",
        NULL,
        make_kernel_filter_func(query_cache)
      )

      source <- register_source()

      x = list(
        rawFields = source$rawFields,
        i18nLang = lang,
        visSpec = visConfig,
        dark = dark,
        toolbarExclude = toolbarExclude,
        useKernel = TRUE,
        fieldMetas = source$fieldMetas,
        endpointPath = path,
        autoTemporalDrill = auto_temporal_options$autoTemporalDrill,
        autoTemporalDrillMaxGroups = auto_temporal_options$autoTemporalDrillMaxGroups
      )

      output$gwalkr_kernel = renderGwalkr({
        htmlwidgets::createWidget(
          name = 'gwalkr',
          x,
          package = 'GWalkR',
          width = '100%',
          height = '100%'
        )
      })
      session$onSessionEnded(function() {
        cat("GwalkR closed")
        duckdb_unregister_con()
        stopApp()
      })
    },

    options = app_options
  )

  app
}

gwalkr_kernel <- function(data, lang, dark, rawFields, visConfig, toolbarExclude, autoTemporalDrill = TRUE, autoTemporalDrillMaxGroups = 1000L) {
  app <- gwalkr_kernel_app(
    register_source = function() {
      duckdb_register_con(data)
      list(
        rawFields = rawFields,
        fieldMetas = duckdb_get_field_meta()
      )
    },
    lang = lang,
    dark = dark,
    visConfig = visConfig,
    toolbarExclude = toolbarExclude,
    autoTemporalDrill = autoTemporalDrill,
    autoTemporalDrillMaxGroups = autoTemporalDrillMaxGroups
  )
  if (interactive()) app
}

gwalkr_parquet_kernel <- function(path, lang, dark, columnSpecs, visConfig, toolbarExclude, hivePartitioning, unionByName, autoTemporalDrill = TRUE, autoTemporalDrillMaxGroups = 1000L) {
  app <- gwalkr_kernel_app(
    register_source = function() {
      duckdb_register_parquet(path, columnSpecs, hivePartitioning, unionByName)
    },
    lang = lang,
    dark = dark,
    visConfig = visConfig,
    toolbarExclude = toolbarExclude,
    autoTemporalDrill = autoTemporalDrill,
    autoTemporalDrillMaxGroups = autoTemporalDrillMaxGroups
  )
  if (interactive()) app
}
