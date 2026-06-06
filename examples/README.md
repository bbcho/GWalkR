# GWalkR Examples

## Lazy Parquet: NYC Taxi

Run from the repository root:

```bash
Rscript --vanilla examples/lazy_parquet_nyc_taxi.R
```

The script downloads official NYC TLC Yellow Taxi Parquet files into `data/nyc_taxi_yellow/`, prints a DuckDB row count, and launches `gwalkr_parquet()` over the folder.

By default it downloads January 2024, which is about 2.96 million rows. To download multiple months:

```bash
GWALKR_TAXI_MONTHS=2024-01,2024-02,2024-03 Rscript --vanilla examples/lazy_parquet_nyc_taxi.R
```

To only download and inspect the dataset without launching Shiny:

```bash
GWALKR_LAUNCH=false Rscript --vanilla examples/lazy_parquet_nyc_taxi.R
```

The example disables DuckDB ICU loading by default to avoid runtime extension installation. To load ICU for timezone handling, set `GWALKR_LOAD_ICU=true`; to also allow DuckDB to install the extension at runtime, set `GWALKR_INSTALL_ICU=true`.
