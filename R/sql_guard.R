KERNEL_SQL_TABLE <- PARQUET_TABLE_NAME

scan_sql_for_guard <- function(sql) {
  chars <- strsplit(sql, "", fixed = TRUE)[[1]]
  structural <- chars
  without_strings <- chars
  string_markers <- chars
  mode <- "normal"
  has_semicolon <- FALSE
  has_comment <- FALSE

  i <- 1
  while (i <= length(chars)) {
    ch <- chars[[i]]
    next_ch <- if (i < length(chars)) chars[[i + 1]] else ""

    if (mode == "normal") {
      if (ch == "'") {
        structural[[i]] <- " "
        without_strings[[i]] <- " "
        string_markers[[i]] <- "'"
        mode <- "single"
      } else if (ch == "\"") {
        structural[[i]] <- " "
        mode <- "double"
      } else if (ch == ";" ) {
        has_semicolon <- TRUE
      } else if (ch == "-" && next_ch == "-") {
        has_comment <- TRUE
      } else if (ch == "/" && next_ch == "*") {
        has_comment <- TRUE
      }
    } else if (mode == "single") {
      structural[[i]] <- " "
      without_strings[[i]] <- " "
      string_markers[[i]] <- " "
      if (ch == "'" && next_ch == "'") {
        structural[[i + 1]] <- " "
        without_strings[[i + 1]] <- " "
        string_markers[[i + 1]] <- " "
        i <- i + 1
      } else if (ch == "'") {
        string_markers[[i]] <- "'"
        mode <- "normal"
      }
    } else if (mode == "double") {
      structural[[i]] <- " "
      if (ch == "\"" && next_ch == "\"") {
        structural[[i + 1]] <- " "
        i <- i + 1
      } else if (ch == "\"") {
        mode <- "normal"
      }
    }

    i <- i + 1
  }

  list(
    structural = paste(structural, collapse = ""),
    withoutStrings = paste(without_strings, collapse = ""),
    stringMarkers = paste(string_markers, collapse = ""),
    hasSemicolon = has_semicolon,
    hasComment = has_comment,
    hasUnclosedQuote = mode != "normal"
  )
}

sql_guard_tokens <- function(structural_sql) {
  matches <- gregexpr("[A-Za-z_][A-Za-z0-9_]*", structural_sql, perl = TRUE)[[1]]
  if (identical(matches, -1L)) {
    return(character())
  }

  tokens <- regmatches(structural_sql, list(matches))[[1]]
  tolower(tokens)
}

regex_escape <- function(value) {
  gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", value)
}

sql_mentions_kernel_table <- function(sql_without_strings, table_name = KERNEL_SQL_TABLE) {
  table_pattern <- paste0(
    "(^|[^[:alnum:]_])",
    "\"?",
    regex_escape(table_name),
    "\"?",
    "([^[:alnum:]_]|$)"
  )
  grepl(table_pattern, sql_without_strings, ignore.case = TRUE, perl = TRUE)
}

validate_kernel_sql <- function(sql, table_name = KERNEL_SQL_TABLE) {
  if (!is.character(sql) || length(sql) != 1 || is.na(sql) || !nzchar(trimws(sql))) {
    return(list(ok = FALSE, message = "SQL query is required."))
  }

  scan <- scan_sql_for_guard(sql)
  if (scan$hasUnclosedQuote) {
    return(list(ok = FALSE, message = "SQL query has an unclosed quoted string or identifier."))
  }
  if (scan$hasComment) {
    return(list(ok = FALSE, message = "SQL comments are not allowed in kernel queries."))
  }
  if (scan$hasSemicolon) {
    return(list(ok = FALSE, message = "Multiple SQL statements are not allowed in kernel queries."))
  }

  tokens <- sql_guard_tokens(scan$structural)
  if (length(tokens) == 0 || !(tokens[[1]] %in% c("select", "with"))) {
    return(list(ok = FALSE, message = "Kernel queries must be SELECT statements."))
  }
  if (!("from" %in% tokens)) {
    return(list(ok = FALSE, message = "Kernel queries must read from the registered table."))
  }
  if (grepl("\\b(from|join)\\s*'", scan$stringMarkers, ignore.case = TRUE, perl = TRUE)) {
    return(list(ok = FALSE, message = "Kernel queries cannot read SQL string-literal relations."))
  }

  blocked_tokens <- c(
    "alter", "attach", "call", "checkpoint", "copy", "create", "delete", "detach",
    "drop", "export", "force", "import", "insert", "install", "load", "merge",
    "pragma", "reset", "rollback", "set", "truncate", "update", "vacuum",
    "read_blob", "read_csv", "read_csv_auto", "read_json", "read_json_auto",
    "read_ndjson", "read_ndjson_auto", "read_parquet", "read_text",
    "glob", "parquet_scan", "sqlite_scan", "postgres_scan", "mysql_scan",
    "information_schema", "pg_catalog", "duckdb_columns", "duckdb_databases",
    "duckdb_functions", "duckdb_schemas", "duckdb_secrets", "duckdb_settings",
    "duckdb_tables", "duckdb_views"
  )
  matched_blocked <- intersect(tokens, blocked_tokens)
  if (length(matched_blocked) > 0) {
    return(list(ok = FALSE, message = paste0("Kernel query contains blocked SQL token: ", matched_blocked[[1]], ".")))
  }

  if (!sql_mentions_kernel_table(scan$withoutStrings, table_name)) {
    return(list(ok = FALSE, message = paste0("Kernel query must reference ", table_name, ".")))
  }

  list(ok = TRUE, message = NULL)
}
