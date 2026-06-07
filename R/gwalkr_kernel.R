utils::globalVariables(c(".rs.invokeShinyPaneViewer"))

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

gwalkr_kernel_app <- function(register_source, lang, dark, visConfig, toolbarExclude, autoTemporalDrill = TRUE, autoTemporalDrillMaxGroups = 1000L) {
  cat("GWalkR kernel mode initialized...\n")
  cat("Note: The console is unavailable while running a Shiny app. You can stop the app to use the console.\n")
  auto_temporal_options <- validate_auto_temporal_drill_options(autoTemporalDrill, autoTemporalDrillMaxGroups)

  filter_func <- function(data, req) {
    query <- parseQueryString(req$QUERY_STRING)
    validation <- validate_kernel_sql(query$sql)
    if (!validation$ok) {
      return(httpResponse(
        status = 400L,
        content_type = "application/json",
        content = toJSON(
          list(error = validation$message),
          auto_unbox = TRUE
        )
      ))
    }

    res <- duckdb_get_data(query$sql)
    res <- convert_timestamps_in_df(res)

    json <- toJSON(
      res,
      auto_unbox = TRUE
    )

    httpResponse(
      status = 200L,
      content_type = "application/json",
      content = json
    )
  }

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
      path <- session$registerDataObj(
        "GWALKR",
        NULL,
        filter_func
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
