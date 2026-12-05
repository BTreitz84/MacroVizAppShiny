# MacroVizAppShiny

Shiny app for exploring how US macro and factor series relate to each other: scatter with fit, both series over time with recession shading, and correlations by decade. Monthly data, 100 variables, 1920 to the latest complete month.

## Update the data, then run

From the project root, in this order:

```r
source("update_data/update_fred.R")
source("update_data/update_factors.R")
source("scripts/build_data.R")
shiny::runApp()
```

- `update_fred.R` downloads every FRED series in the catalog (plus the NBER recession flag) and stops at the last complete month.
- `update_factors.R` downloads the factor returns: Ken French, AQR and the q-factors.
- `build_data.R` turns the raw downloads into the panel the app reads.
- The app only reads `data/processed/`. It never downloads or transforms anything.

### FRED API key

Either set `FRED_API_KEY` in a project `.Renviron`, or put the key alone in `secrets/fred_api_key.txt`. Both are git-ignored.

## Tests

```r
source("tests/testthat.R")
```

## How it fits together

| Path | Role |
| --- | --- |
| `config/variable_catalog.csv` | One row per variable: label, group, unit, source, source id, native frequency, transform. Add or rename a variable here. |
| `update_data/` | The two update scripts. Drivers only. |
| `scripts/build_data.R` | Driver: raw downloads to processed panel. |
| `data/raw/fred/` | FRED observations, series info (title, units, dates) and a failures file. |
| `data/raw/factors/` | Factor returns, series info and a failures file. |
| `data/raw/update_meta.parquet` | One row per update run: run id, timestamp, git commit, series requested and failed, date range, runtime, warnings. |
| `data/raw/macro_data_2023-04.xlsx` | Frozen April 2023 workbook. Source only for the 27 `legacy` variables below. |
| `data/processed/macro_panel.parquet` | Clean monthly panel the app reads. |
| `data/processed/build_meta.parquet` | One row per build: run id, update run ids, data vintage, sample, parameters, runtime, warnings. |
| `data/processed/build_issues.csv` | Data-quality findings from each build. Nothing is dropped silently. |
| `R/fetch_*.R` | FRED and factor downloads and parsers. |
| `R/assemble.R` | Joins every source onto one monthly grid, fills quarterly series, applies transforms. |
| `R/ingest.R`, `R/quality.R` | Validation and data-quality checks. |
| `R/transform.R`, `R/stats.R`, `R/viz.R` | Lags and windows, correlations, charts. |
| `R/app_ui.R`, `R/app_server.R`, `app.R` | The Shiny app. Shiny sources everything in `R/` automatically. |

## How the data is built

- Daily and weekly FRED series are averaged to months by FRED. Quarterly series are carried across the three months of their quarter.
- `yoy_pct` variables are year-over-year percent changes computed from the raw levels. Factor returns are monthly percent returns.
- Where a variable's source is `legacy`, the values come from the frozen workbook and stop at its end date. These are flagged as stale in `build_issues.csv`. The reasons: ICE BofA BBB and CCC yields (FRED now keeps only three years), the Wilshire 5000 (removed from FRED), the BBK subcomponents (no FRED series), and the VOL, CMS, mispricing, anomaly and LIQF series (the authors stopped publishing at the old addresses).
- Lags rely on the panel being a complete monthly sequence. The build stops if it is not.
