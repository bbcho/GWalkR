# Lazy Parquet GWalkR example using NYC TLC Yellow Taxi trip records.
#
# Run from the GWalkR repo root:
#   Rscript --vanilla examples/lazy_parquet_nyc_taxi.R
#
# Download more months for a larger local dataset:
#   GWALKR_TAXI_MONTHS=2024-01,2024-02,2024-03 Rscript --vanilla examples/lazy_parquet_nyc_taxi.R
#
# Only download/inspect data without launching Shiny:
#   GWALKR_LAUNCH=false Rscript --vanilla examples/lazy_parquet_nyc_taxi.R

args <- commandArgs(FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
script_path <- if (length(file_arg) > 0) sub("^--file=", "", file_arg[[1]]) else "examples/lazy_parquet_nyc_taxi.R"
repo_root <- normalizePath(file.path(dirname(script_path), ".."), mustWork = TRUE)
setwd(repo_root)

renv_library <- NULL
if (requireNamespace("renv", quietly = TRUE)) {
  renv_library <- renv::paths$library(project = repo_root)
  .libPaths(c(renv_library, .libPaths()))
}

required <- c("GWalkR", "DBI", "duckdb")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing) > 0) {
  stop(
    "Missing packages: ", paste(missing, collapse = ", "), ". ",
    "Run renv::restore(), then install this package into renv with R CMD INSTALL.",
    call. = FALSE
  )
}

months <- strsplit(Sys.getenv("GWALKR_TAXI_MONTHS", "2024-01"), ",", fixed = TRUE)[[1]]
months <- trimws(months[nzchar(trimws(months))])
if (length(months) == 0) {
  stop("GWALKR_TAXI_MONTHS did not contain any YYYY-MM month values", call. = FALSE)
}

data_dir <- file.path(repo_root, "data", "nyc_taxi_yellow")
dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)

download_trip_file <- function(month) {
  if (!grepl("^20[0-9]{2}-[0-9]{2}$", month)) {
    stop("Invalid month '", month, "'. Use YYYY-MM, for example 2024-01.", call. = FALSE)
  }

  file_name <- paste0("yellow_tripdata_", month, ".parquet")
  dest <- file.path(data_dir, file_name)
  url <- paste0("https://d37ci6vzurychx.cloudfront.net/trip-data/", file_name)

  if (!file.exists(dest) || file.info(dest)$size == 0) {
    message("Downloading ", url)
    utils::download.file(url, dest, mode = "wb", quiet = FALSE)
  } else {
    message("Using existing ", dest)
  }

  dest
}

files <- vapply(months, download_trip_file, character(1))

con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

source_glob <- file.path(data_dir, "*.parquet")
count_sql <- paste0("SELECT count(*) AS rows FROM read_parquet(", DBI::dbQuoteString(con, source_glob), ")")
row_count <- DBI::dbGetQuery(con, count_sql)$rows[[1]]

message("Downloaded files:")
message(paste("  -", files), sep = "\n")
message("Rows available through DuckDB: ", format(row_count, big.mark = ","))

column_specs <- list(
  VendorID = list(analyticalType = "dimension", semanticType = "nominal"),
  RatecodeID = list(analyticalType = "dimension", semanticType = "nominal"),
  PULocationID = list(analyticalType = "dimension", semanticType = "nominal"),
  DOLocationID = list(analyticalType = "dimension", semanticType = "nominal"),
  payment_type = list(analyticalType = "dimension", semanticType = "nominal")
)

launch <- tolower(Sys.getenv("GWALKR_LAUNCH", "true")) %in% c("true", "t", "1", "yes", "y")
if (!launch) {
  message("GWALKR_LAUNCH=false, so not launching the widget.")
  quit(save = "no")
}

# Avoid DuckDB extension downloads in local examples. Set this to TRUE if you
# specifically need DuckDB's ICU timezone extension.
options(
  GWalkR.loadIcu = tolower(Sys.getenv("GWALKR_LOAD_ICU", "false")) %in% c("true", "t", "1", "yes", "y"),
  GWalkR.installIcu = tolower(Sys.getenv("GWALKR_INSTALL_ICU", "false")) %in% c("true", "t", "1", "yes", "y")
)

message("Launching gwalkr_parquet() over ", data_dir)
GWalkR::gwalkr_parquet(
  data_dir,
  columnSpecs = column_specs,
  hivePartitioning = FALSE,
  unionByName = FALSE
)
