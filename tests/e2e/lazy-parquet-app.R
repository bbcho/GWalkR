#!/usr/bin/env Rscript

package_root <- normalizePath(Sys.getenv("GWALKR_ROOT", getwd()), mustWork = TRUE)
project_root <- normalizePath(Sys.getenv("GWALKR_PROJECT_ROOT", file.path(package_root, "..")), mustWork = TRUE)
setwd(package_root)

if (!requireNamespace("renv", quietly = TRUE)) {
  stop("renv is required. Install renv, then run renv::restore().", call. = FALSE)
}

renv_library <- renv::paths$library(project = project_root)
.libPaths(c(renv_library, .libPaths()))

required <- c("pkgload", "shiny", "duckdb", "DBI")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  stop("Missing R packages in project-root renv library: ", paste(missing, collapse = ", "), ". From the project root, run renv::restore().", call. = FALSE)
}

bundle <- file.path(package_root, "inst", "htmlwidgets", "lib", "gwalkr", "gwalkr-app.iife.js")
if (!file.exists(bundle)) {
  stop("Missing built widget bundle. Run `cd web_app && yarn install && yarn run build` before E2E.", call. = FALSE)
}

pkgload::load_all(package_root, quiet = TRUE, export_all = TRUE)

parquet_dir <- tempfile("gwalkr-e2e-parquet-")
dir.create(parquet_dir)

fixture_con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
on.exit({
  try(DBI::dbDisconnect(fixture_con, shutdown = TRUE), silent = TRUE)
  unlink(parquet_dir, recursive = TRUE, force = TRUE)
}, add = TRUE)

DBI::dbExecute(fixture_con, "CREATE TABLE part1 AS SELECT 1::BIGINT AS id, 'alpha' AS category, DATE '2024-01-01' AS event_date, 10.5 AS value")
DBI::dbExecute(fixture_con, "CREATE TABLE part2 AS SELECT 2::BIGINT AS id, 'beta' AS category, DATE '2024-01-02' AS event_date, 20.5 AS value")
DBI::dbExecute(fixture_con, paste0("COPY part1 TO ", DBI::dbQuoteString(fixture_con, file.path(parquet_dir, "part1.parquet")), " (FORMAT parquet)"))
DBI::dbExecute(fixture_con, paste0("COPY part2 TO ", DBI::dbQuoteString(fixture_con, file.path(parquet_dir, "part2.parquet")), " (FORMAT parquet)"))

options(GWalkR.loadIcu = FALSE)

app <- gwalkr_kernel_app(
  register_source = function() {
    duckdb_register_parquet(parquet_dir)
  },
  lang = "en",
  dark = "light",
  visConfig = NULL,
  toolbarExclude = list()
)

port <- as.integer(Sys.getenv("PORT", "3857"))
cat("GWALKR_E2E_READY_PORT=", port, "\n", sep = "")
shiny::runApp(app, host = "127.0.0.1", port = port, launch.browser = FALSE)
