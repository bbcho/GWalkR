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
  expect_equal(fields[[1]]$semanticType, "nominal")
  expect_equal(fields[[1]]$analyticType, "dimension")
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
  glob <- file.path(dir, "**", "*.parquet")
  expect_equal(normalize_parquet_path(glob), glob)
})

test_that("Parquet path validation rejects empty directories and unmatched globs", {
  dir <- withr::local_tempdir()
  expect_error(normalize_parquet_path(dir), "does not contain any Parquet")
  expect_error(normalize_parquet_path(file.path(dir, "*.parquet")), "did not match any files")
})

test_that("lazy schema treats numeric IDs and codes as dimensions", {
  schema <- data.frame(
    column_name = c("VendorID", "payment_type", "fare_amount"),
    column_type = c("BIGINT", "INTEGER", "DOUBLE"),
    stringsAsFactors = FALSE
  )

  fields <- raw_fields_from_duckdb_schema(schema)
  expect_equal(fields[[1]]$semanticType, "nominal")
  expect_equal(fields[[1]]$analyticType, "dimension")
  expect_equal(fields[[2]]$semanticType, "nominal")
  expect_equal(fields[[2]]$analyticType, "dimension")
  expect_equal(fields[[3]]$semanticType, "quantitative")
  expect_equal(fields[[3]]$analyticType, "measure")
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

test_that("DuckDB data queries preserve zero-row data frames", {
  skip_if_not_installed("duckdb")
  withr::local_options(list(GWalkR.loadIcu = FALSE))

  duckdb_register_con(data.frame(id = 1:2, value = c(10, 20)))
  withr::defer(duckdb_unregister_con(), testthat::teardown_env())

  result <- duckdb_get_data("SELECT * FROM gwalkr_mid_table WHERE id > 10")
  expect_s3_class(result, "data.frame")
  expect_equal(nrow(result), 0)
  expect_equal(names(result), c("id", "value"))
})

test_that("kernel query cache reports misses and hits", {
  skip_if_not_installed("duckdb")
  withr::local_options(list(GWalkR.loadIcu = FALSE))

  duckdb_register_con(data.frame(id = 1:2, value = c(10, 20)))
  withr::defer(duckdb_unregister_con(), testthat::teardown_env())

  cache <- new_kernel_query_cache()
  sql <- 'SELECT count(*) AS n FROM "gwalkr_mid_table"'

  first <- run_kernel_query(sql, cache)
  second <- run_kernel_query(paste0("  ", sql, "\n"), cache)

  expect_equal(first$status, 200L)
  expect_equal(second$status, 200L)
  expect_equal(first$headers[["X-GWalkR-Cache"]], "miss")
  expect_equal(second$headers[["X-GWalkR-Cache"]], "hit")
  expect_equal(first$headers[["X-GWalkR-Row-Count"]], "1")
  expect_equal(first$headers[["X-GWalkR-Json-Bytes"]], as.character(nchar(first$content, type = "bytes")))
  expect_equal(jsonlite::fromJSON(first$content)$n[[1]], 2)
  expect_equal(length(cache$keys), 1)
})

test_that("kernel query cache preserves zero-row results", {
  skip_if_not_installed("duckdb")
  withr::local_options(list(GWalkR.loadIcu = FALSE))

  duckdb_register_con(data.frame(id = 1:2, value = c(10, 20)))
  withr::defer(duckdb_unregister_con(), testthat::teardown_env())

  cache <- new_kernel_query_cache()
  sql <- 'SELECT * FROM "gwalkr_mid_table" WHERE "id" > 10'

  first <- run_kernel_query(sql, cache)
  second <- run_kernel_query(sql, cache)

  expect_equal(first$status, 200L)
  expect_equal(second$headers[["X-GWalkR-Cache"]], "hit")
  expect_equal(first$headers[["X-GWalkR-Row-Count"]], "0")
  expect_equal(first$headers[["X-GWalkR-Json-Bytes"]], "2")
  expect_equal(as.character(first$content), "[]")
})

test_that("kernel query cache skips unsafe SQL", {
  cache <- new_kernel_query_cache()

  result <- run_kernel_query("SELECT * FROM read_parquet('/tmp/data.parquet')", cache)

  expect_equal(result$status, 400L)
  expect_equal(length(cache$keys), 0)
  expect_match(jsonlite::fromJSON(result$content)$error, "blocked SQL token")
})

test_that("kernel query cache stores converted timestamps", {
  skip_if_not_installed("duckdb")
  withr::local_options(list(GWalkR.loadIcu = FALSE))

  timestamp <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC")
  duckdb_register_con(data.frame(event_time = timestamp, value = 1))
  withr::defer(duckdb_unregister_con(), testthat::teardown_env())

  cache <- new_kernel_query_cache()
  result <- run_kernel_query('SELECT "event_time" FROM "gwalkr_mid_table"', cache)
  body <- jsonlite::fromJSON(result$content)

  expect_equal(result$headers[["X-GWalkR-Cache"]], "miss")
  expect_equal(body$event_time[[1]], as.numeric(timestamp) * 1000)
})

test_that("kernel query cache evicts least recently used entries", {
  cache <- new_kernel_query_cache(2)

  kernel_cache_set(cache, "a", data.frame(value = 1))
  kernel_cache_set(cache, "b", data.frame(value = 2))
  expect_true(kernel_cache_get(cache, "a")$hit)
  kernel_cache_set(cache, "c", data.frame(value = 3))

  expect_equal(cache$keys, c("a", "c"))
  expect_false(kernel_cache_get(cache, "b")$hit)
})

test_that("kernel SQL guard allows chart reads and rejects unsafe SQL", {
  allowed <- validate_kernel_sql("SELECT count(*) AS n FROM \"gwalkr_mid_table\" WHERE \"category\" = 'a;b' LIMIT 1")
  expect_true(allowed$ok)
  temporal_probe <- validate_kernel_sql("SELECT approx_count_distinct(date_trunc('hour', \"event_time\")) AS \"hour\" FROM \"gwalkr_mid_table\"")
  expect_true(temporal_probe$ok)

  expect_false(validate_kernel_sql("SELECT * FROM \"gwalkr_mid_table\"; DROP VIEW \"gwalkr_mid_table\"")$ok)
  expect_false(validate_kernel_sql("COPY (SELECT * FROM gwalkr_mid_table) TO '/tmp/out.csv'")$ok)
  expect_false(validate_kernel_sql("SELECT * FROM read_parquet('/tmp/data.parquet')")$ok)
  expect_false(validate_kernel_sql("SELECT * FROM '/tmp/data.parquet', gwalkr_mid_table")$ok)
  expect_false(validate_kernel_sql("INSTALL httpfs")$ok)
  expect_false(validate_kernel_sql("SELECT * FROM information_schema.tables")$ok)
  expect_false(validate_kernel_sql("SELECT 1")$ok)
  expect_false(validate_kernel_sql("SELECT 1 AS \"gwalkr_mid_table\"")$ok)
  expect_false(validate_kernel_sql("SELECT * FROM gwalkr_mid_table -- trailing comment")$ok)
})

test_that("auto temporal drill options validate", {
  expect_equal(
    validate_auto_temporal_drill_options(TRUE, 1000),
    list(autoTemporalDrill = TRUE, autoTemporalDrillMaxGroups = 1000L)
  )
  expect_equal(
    validate_auto_temporal_drill_options(FALSE, 25.8),
    list(autoTemporalDrill = FALSE, autoTemporalDrillMaxGroups = 25L)
  )
  expect_error(validate_auto_temporal_drill_options(NA, 1000), "autoTemporalDrill")
  expect_error(validate_auto_temporal_drill_options(TRUE, 0), "autoTemporalDrillMaxGroups")
})
