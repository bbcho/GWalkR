PARQUET_TABLE_NAME <- "gwalkr_mid_table"

is_glob_path <- function(path) {
  grepl("[*?\\[]", path)
}

normalize_parquet_path <- function(path) {
  if (!is.character(path) || length(path) != 1 || is.na(path) || !nzchar(path)) {
    stop("path must be a non-empty character string")
  }

  if (is_glob_path(path)) {
    validate_parquet_glob_path(path)
    return(path)
  }

  if (dir.exists(path)) {
    validate_parquet_directory(path)
    return(file.path(normalizePath(path, mustWork = TRUE), "**", "*.parquet"))
  }

  if (file.exists(path)) {
    return(normalizePath(path, mustWork = TRUE))
  }

  stop("path must point to an existing Parquet file, directory, or glob")
}

validate_parquet_directory <- function(path) {
  parquet_files <- list.files(
    path,
    pattern = "[.]parquet$",
    recursive = TRUE,
    full.names = TRUE,
    ignore.case = TRUE
  )
  if (length(parquet_files) == 0) {
    stop("path directory does not contain any Parquet files")
  }
  invisible(path)
}

glob_base_dir <- function(path) {
  first_glob <- regexpr("[*?\\[]", path, perl = TRUE)
  if (first_glob[[1]] < 0) {
    return(dirname(path))
  }

  prefix <- substr(path, 1, first_glob[[1]] - 1)
  if (!nzchar(prefix)) {
    return(".")
  }
  if (grepl("[/\\\\]$", prefix)) {
    return(sub("[/\\\\]+$", "", prefix))
  }
  dirname(prefix)
}

validate_parquet_glob_path <- function(path) {
  base_dir <- glob_base_dir(path)
  if (!dir.exists(base_dir)) {
    stop("path glob base directory does not exist")
  }

  matches <- Sys.glob(path)
  if (length(matches) == 0 && !grepl("\\*\\*", path)) {
    stop("path glob did not match any files")
  }
  if (length(matches) > 0 && !any(tolower(tools::file_ext(matches)) == "parquet")) {
    stop("path glob did not match any Parquet files")
  }

  invisible(path)
}

sql_bool <- function(value, name) {
  if (!is.logical(value) || length(value) != 1 || is.na(value)) {
    stop(paste0(name, " must be TRUE or FALSE"))
  }
  if (isTRUE(value)) "TRUE" else "FALSE"
}

build_read_parquet_expr <- function(con, path, hivePartitioning = TRUE, unionByName = FALSE) {
  path_sql <- as.character(DBI::dbQuoteString(con, normalize_parquet_path(path)))
  paste0(
    "read_parquet(",
    path_sql,
    ", hive_partitioning = ",
    sql_bool(hivePartitioning, "hivePartitioning"),
    ", union_by_name = ",
    sql_bool(unionByName, "unionByName"),
    ")"
  )
}

duckdb_schema_column_names <- function(schema) {
  if ("column_name" %in% names(schema)) {
    return(schema$column_name)
  }
  if ("column_name" %in% tolower(names(schema))) {
    return(schema[[which(tolower(names(schema)) == "column_name")[1]]])
  }
  stop("DuckDB DESCRIBE result did not include a column_name column")
}

duckdb_schema_column_types <- function(schema) {
  if ("column_type" %in% names(schema)) {
    return(schema$column_type)
  }
  if ("column_type" %in% tolower(names(schema))) {
    return(schema[[which(tolower(names(schema)) == "column_type")[1]]])
  }
  stop("DuckDB DESCRIBE result did not include a column_type column")
}

normalize_duckdb_type <- function(column_type) {
  toupper(trimws(as.character(column_type)))
}

is_duckdb_numeric_type <- function(column_type) {
  type <- normalize_duckdb_type(column_type)
  grepl("^(U?TINYINT|U?SMALLINT|U?INTEGER|U?BIGINT|HUGEINT|UHUGEINT|FLOAT|DOUBLE|REAL|DECIMAL|NUMERIC)", type)
}

is_duckdb_temporal_type <- function(column_type) {
  type <- normalize_duckdb_type(column_type)
  grepl("^(DATE|TIME|TIMESTAMP)", type) || type %in% c("TIMESTAMPTZ")
}

is_likely_identifier_field <- function(field_name) {
  normalized <- gsub("[^a-z0-9]+", "_", tolower(as.character(field_name)))
  grepl("(^id$|_id$|id$|^key$|_key$|key$|^code$|_code$|code$|^type$|_type$|type$|^flag$|_flag$|flag$)", normalized)
}

duckdb_field_meta_type <- function(column_type) {
  type <- normalize_duckdb_type(column_type)
  if (grepl("TIMESTAMP.*TIME ZONE", type) || type %in% c("TIMESTAMPTZ")) {
    return("datetime_tz")
  }
  if (is_duckdb_temporal_type(type)) {
    return("datetime")
  }
  if (is_duckdb_numeric_type(type)) {
    return("number")
  }
  "string"
}

infer_semantic_from_duckdb_type <- function(column_type, field_name) {
  if (is_geo_field(field_name)) {
    return("quantitative")
  }
  if (is_duckdb_temporal_type(column_type)) {
    return("temporal")
  }
  if (is_duckdb_numeric_type(column_type) && is_likely_identifier_field(field_name)) {
    return("nominal")
  }
  if (is_duckdb_numeric_type(column_type)) {
    return("quantitative")
  }
  "nominal"
}

infer_analytic_from_duckdb_type <- function(column_type, field_name) {
  if (is_geo_field(field_name)) {
    return("dimension")
  }
  if (is_duckdb_numeric_type(column_type) && is_likely_identifier_field(field_name)) {
    return("dimension")
  }
  if (is_duckdb_numeric_type(column_type)) {
    return("measure")
  }
  "dimension"
}

raw_fields_from_duckdb_schema <- function(schema, columnSpecs = list()) {
  validate_columnSpecs(columnSpecs)

  cols <- duckdb_schema_column_names(schema)
  types <- duckdb_schema_column_types(schema)

  lapply(seq_along(cols), function(i) {
    col <- cols[[i]]
    column_type <- types[[i]]
    list(
      fid = fname_encode(col),
      name = col,
      semanticType = if (col %in% names(columnSpecs)) columnSpecs[[col]]$semanticType else infer_semantic_from_duckdb_type(column_type, col),
      analyticType = if (col %in% names(columnSpecs)) columnSpecs[[col]]$analyticalType else infer_analytic_from_duckdb_type(column_type, col)
    )
  })
}

field_metas_from_duckdb_schema <- function(schema) {
  cols <- duckdb_schema_column_names(schema)
  types <- duckdb_schema_column_types(schema)

  lapply(seq_along(cols), function(i) {
    list(
      key = fname_encode(cols[[i]]),
      type = duckdb_field_meta_type(types[[i]])
    )
  })
}

build_encoded_select_list <- function(con, column_names) {
  paste(
    vapply(column_names, function(column_name) {
      source_id <- as.character(DBI::dbQuoteIdentifier(con, column_name))
      encoded_id <- as.character(DBI::dbQuoteIdentifier(con, fname_encode(column_name)))
      paste(source_id, "AS", encoded_id)
    }, character(1)),
    collapse = ", "
  )
}

build_parquet_view_sql <- function(con, schema, read_expr) {
  select_list <- build_encoded_select_list(con, duckdb_schema_column_names(schema))
  paste0(
    "CREATE VIEW ",
    as.character(DBI::dbQuoteIdentifier(con, PARQUET_TABLE_NAME)),
    " AS SELECT ",
    select_list,
    " FROM ",
    read_expr
  )
}

describe_parquet_source <- function(con, path, hivePartitioning = TRUE, unionByName = FALSE) {
  read_expr <- build_read_parquet_expr(con, path, hivePartitioning, unionByName)
  schema <- DBI::dbGetQuery(con, paste0("DESCRIBE SELECT * FROM ", read_expr))
  if (nrow(schema) == 0) {
    stop("Parquet source did not expose any columns")
  }
  list(readExpr = read_expr, schema = schema)
}
