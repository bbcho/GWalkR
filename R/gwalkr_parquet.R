#' Create GWalkR Interface from Parquet Files
#'
#' Use this function to create a GWalkR interface over Parquet data without
#' serializing the full dataset into the browser. The data is queried lazily
#' through DuckDB and Shiny kernel computation.
#'
#' @import htmlwidgets
#' @import openssl
#' @importFrom jsonlite toJSON
#' @import shiny
#' @import shinycssloaders
#' @import DBI
#'
#' @param path A Parquet file, directory, or glob path. Directories are scanned recursively for `*.parquet`.
#' @param lang A character string specifying the language for the widget. Possible values are "en" (default), "ja", "zh".
#' @param dark A character string specifying the dark mode preference. Possible values are "light" (default), "dark", "media".
#' @param columnSpecs An optional list of lists to manually specify the types of some columns in the Parquet source.
#' @param visConfig An optional config string to reproduce your chart.
#' @param visConfigFile An optional config file path to reproduce your chart.
#' @param toolbarExclude An optional list of strings to exclude tools from toolbar UI.
#' @param hivePartitioning Whether DuckDB should infer Hive partition columns. Default is TRUE.
#' @param unionByName Whether DuckDB should union mismatched Parquet schemas by name. Default is FALSE.
#' @param autoTemporalDrill Whether dropped raw temporal fields should be replaced with a visible date drill field. Default is TRUE.
#' @param autoTemporalDrillMaxGroups Maximum estimated groups for the automatically selected temporal drill level. Default is 1000.
#'
#' @return A Shiny-backed GWalkR interface when called interactively.
#'
#' @examples
#' \dontrun{
#' gwalkr_parquet("data/parquet-folder")
#' }
#'
#' @export
gwalkr_parquet <- function(path, lang = "en", dark = "light", columnSpecs = list(), visConfig = NULL, visConfigFile = NULL, toolbarExclude = list(), hivePartitioning = TRUE, unionByName = FALSE, autoTemporalDrill = TRUE, autoTemporalDrillMaxGroups = 1000L) {
  if (!requireNamespace("duckdb", quietly = TRUE)) {
    stop("The 'duckdb' package is required for gwalkr_parquet(). Please install it with install.packages('duckdb').", call. = FALSE)
  }
  if (!is.null(visConfig) && !is.null(visConfigFile)) stop("visConfig and visConfigFile are mutually exclusive")

  lang <- match.arg(lang, choices = c("en", "ja", "zh"))
  normalized_path <- normalize_parquet_path(path)
  validate_columnSpecs(columnSpecs)

  if (!is.null(visConfigFile)) {
    visConfig <- readLines(visConfigFile, warn=FALSE)
  }

  gwalkr_parquet_kernel(normalized_path, lang, dark, columnSpecs, visConfig, toolbarExclude, hivePartitioning, unionByName, autoTemporalDrill, autoTemporalDrillMaxGroups)
}
