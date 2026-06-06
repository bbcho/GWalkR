make_schema <- function() {
  data.frame(
    column_name = c("id", "category", "event date", "latitude"),
    column_type = c("BIGINT", "VARCHAR", "TIMESTAMP", "DOUBLE"),
    stringsAsFactors = FALSE
  )
}

test_that("DuckDB schema maps to Graphic Walker fields", {
  fields <- raw_fields_from_duckdb_schema(make_schema())

  expect_equal(vapply(fields, `[[`, character(1), "name"), c("id", "category", "event date", "latitude"))
  expect_equal(fields[[1]]$fid, fname_encode("id"))
  expect_equal(fields[[1]]$semanticType, "quantitative")
  expect_equal(fields[[1]]$analyticType, "measure")
  expect_equal(fields[[2]]$semanticType, "nominal")
  expect_equal(fields[[2]]$analyticType, "dimension")
  expect_equal(fields[[3]]$semanticType, "temporal")
  expect_equal(fields[[4]]$analyticType, "dimension")
})

test_that("columnSpecs override schema inference", {
  fields <- raw_fields_from_duckdb_schema(
    make_schema(),
    list(id = list(analyticalType = "dimension", semanticType = "ordinal"))
  )

  expect_equal(fields[[1]]$semanticType, "ordinal")
  expect_equal(fields[[1]]$analyticType, "dimension")
})

test_that("field metas use encoded keys and DuckDB types", {
  metas <- field_metas_from_duckdb_schema(make_schema())

  expect_equal(metas[[1]]$key, fname_encode("id"))
  expect_equal(metas[[1]]$type, "number")
  expect_equal(metas[[2]]$type, "string")
  expect_equal(metas[[3]]$type, "datetime")
})

test_that("Parquet paths normalize files and directories", {
  dir <- withr::local_tempdir()
  file <- file.path(dir, "part.parquet")
  writeBin(raw(), file)

  expect_equal(normalize_parquet_path(file), normalizePath(file, mustWork = TRUE))
  expect_match(normalize_parquet_path(dir), "\\*\\*/\\*\\.parquet$")
  expect_equal(normalize_parquet_path("data/**/*.parquet"), "data/**/*.parquet")
})

test_that("encoded select list quotes source and target identifiers", {
  sql <- build_encoded_select_list(DBI::ANSI(), c("Mixed Case", "a-b.c"))

  expect_match(sql, '"Mixed Case" AS "', fixed = TRUE)
  expect_match(sql, '"a-b.c" AS "', fixed = TRUE)
  expect_match(sql, fname_encode("Mixed Case"), fixed = TRUE)
  expect_match(sql, fname_encode("a-b.c"), fixed = TRUE)
})

make_parquet_fixture <- function() {
  skip_if_not_installed("duckdb")

  dir <- withr::local_tempdir(.local_envir = parent.frame())
  con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  DBI::dbExecute(con, "CREATE TABLE part1 AS SELECT 1::BIGINT AS id, 'a' AS category, DATE '2024-01-01' AS event_date, 10.5 AS value")
  DBI::dbExecute(con, "CREATE TABLE part2 AS SELECT 2::BIGINT AS id, 'b' AS category, DATE '2024-01-02' AS event_date, 20.5 AS value")
  DBI::dbExecute(con, paste0("COPY part1 TO ", DBI::dbQuoteString(con, file.path(dir, "part1.parquet")), " (FORMAT parquet)"))
  DBI::dbExecute(con, paste0("COPY part2 TO ", DBI::dbQuoteString(con, file.path(dir, "part2.parquet")), " (FORMAT parquet)"))
  dir
}

test_that("lazy Parquet registration creates a queryable view", {
  dir <- make_parquet_fixture()
  withr::local_options(list(GWalkR.loadIcu = FALSE))

  source <- duckdb_register_parquet(dir)
  withr::defer(duckdb_unregister_con(), testthat::teardown_env())

  expect_equal(length(source$rawFields), 4)
  expect_true(all(vapply(source$rawFields, function(field) field$fid != field$name, logical(1))))

  view_info <- DBI::dbGetQuery(my_env$con, "SELECT table_type FROM information_schema.tables WHERE table_name = 'gwalkr_mid_table'")
  expect_equal(toupper(view_info$table_type[[1]]), "VIEW")

  id <- fname_encode("id")
  category <- fname_encode("category")
  count <- duckdb_get_data(paste0("SELECT count(*) AS n FROM ", DBI::dbQuoteIdentifier(my_env$con, PARQUET_TABLE_NAME)))
  filtered <- duckdb_get_data(paste0("SELECT ", DBI::dbQuoteIdentifier(my_env$con, id), " AS id FROM ", DBI::dbQuoteIdentifier(my_env$con, PARQUET_TABLE_NAME), " WHERE ", DBI::dbQuoteIdentifier(my_env$con, category), " = 'b'"))

  expect_equal(count$n[[1]], 2)
  expect_equal(filtered$id[[1]], 2)
})
