# Lazy Parquet E2E

These tests are local-only and are not run by `R CMD check`.

Prerequisites from the repository root:

```bash
Rscript --vanilla -e 'library(renv); renv::restore()'
cd web_app
yarn install
yarn run build
cd ..
npx playwright install chromium
```

Run:

```bash
npx playwright test tests/e2e/lazy-parquet.spec.js
```

The Playwright spec starts a Shiny app with `tests/e2e/lazy-parquet-app.R`, which creates temporary Parquet files, registers them through `gwalkr_parquet`'s lazy DuckDB path, and verifies that the widget uses the Shiny SQL endpoint instead of embedding raw rows in the HTML payload.
