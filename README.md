# MacroVizAppShiny

Shiny app for exploring how US macro and factor series relate to each other. Monthly data, 154 variables, 1920 to the latest complete month.

- **Scatter:** dots with a fit, or a connected path that joins the months in time order. Hover a point to see its month and values; click it to mark that month on every chart.
- **Over time:** both series with recession shading, standardized to share one axis, or the rolling and expanding correlation.
- **By period:** one panel per decade, per era (your own start years), or recession vs expansion.
- **Lead / lag:** tries every lead and lag from -24 to +24 months.
- **Relationships:** a correlation heatmap of the X (or Y) variable against a set of variables, sorted from most positive to most negative, that starts with the top k most correlated and lets you add or remove variables freely (the compared variable is named on the chart), and a ranking of every variable by how closely it moves with X (or Y), optionally at its best lead or lag.
- **Data:** a searchable overview table. Click a variable for its source link, definition, coverage, data-quality notes and history chart.
- **Layout:** the variables, lags, dates and correlation measure live in the sidebar; each tab's own options sit in a toolbar at the top of the tab.
- **Everywhere:** Pearson or Spearman (rank) correlation, an optional control variable for partial correlation (Scatter, Over time, By period, Lead / lag), summary cards, famous-relationship presets, a button to swap X and Y, PNG and CSV downloads of the open view, shareable links that reopen the same view, and a light and dark mode.

## Update the data, then run

From the project root, in this order:

```r
source("update_data/update_fred.R")
source("update_data/update_factors.R")
source("update_data/update_shocks.R")
source("update_data/update_shadow_rates.R")
source("scripts/build_data.R")
shiny::runApp()
```

- `update_fred.R` downloads every FRED series in the catalog (plus the NBER recession flag) and stops at the last complete month.
- `update_factors.R` downloads the factor returns: Ken French, AQR and the q-factors.
- `update_shocks.R` copies the published monetary policy shock files from the folder named in `config/shock_source_folder.txt` into `data/raw/shocks/`, reads every series listed in `config/shock_series.csv` at event level, sums it by month (zero in months without an event, only between the series' first and last event month) and compares the sums with the authors' own monthly files (`shock_validation.csv`).
- `update_shadow_rates.R` copies the Krippner and Wu-Xia shadow rate files (the folders are listed in `config/shadow_series.csv`) into `data/raw/shadow_rates/` and reads the US monthly series.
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
| `config/shock_series.csv` | Where each shock series sits in its source file (file, sheet, date and value column). |
| `config/shadow_series.csv` | Where each shadow rate sits in its source file (folder, file, sheet, date and value column). |
| `update_data/` | The four update scripts. Drivers only. |
| `scripts/build_data.R` | Driver: raw downloads to processed panel. |
| `scripts/build_source_compendium.R` | Driver: looks up the FRED provider of every series and writes `docs/data_sources.csv`. |
| `data/raw/fred/` | FRED observations, series info (title, units, dates) and a failures file. |
| `data/raw/factors/` | Factor returns, series info and a failures file. |
| `data/raw/shocks/` | Copies of the shock source files, event-level and monthly shock tables, a series index, the validation table, source file md5 sums and a failures file. |
| `data/raw/shadow_rates/` | Copies of the shadow rate source files, the monthly series, an index, md5 sums and a failures file. |
| `data/raw/update_meta.parquet` | One row per update run: run id, timestamp, git commit, series requested and failed, date range, runtime, warnings. |
| `data/raw/macro_data_2023-04.xlsx` | Frozen April 2023 workbook. Source only for the 3 `legacy` variables below. |
| `data/processed/macro_panel.parquet` | Clean monthly panel the app reads. |
| `data/processed/build_meta.parquet` | One row per build: run id, update run ids, data vintage, sample, parameters, runtime, warnings. |
| `data/processed/build_issues.csv` | Data-quality findings from each build. Nothing is dropped silently. |
| `R/fetch_*.R` | FRED and factor downloads and parsers. |
| `R/assemble.R` | Joins every source onto one monthly grid, fills quarterly series, applies transforms. |
| `R/ingest.R`, `R/quality.R` | Validation and data-quality checks. |
| `R/transform.R`, `R/partial.R`, `R/stats.R`, `R/rolling_correlation.R`, `R/lag_scan.R`, `R/relationships.R`, `R/eras.R`, `R/presets.R` | Lags and windows, correlations (full sample, rolling, expanding, matrices, rankings), eras, presets. |
| `R/shocks.R` | Reads the shock source files, parses their dates, builds the zero-filled monthly series and checks them against the authors' monthly files. |
| `R/shadow_rates.R` | Reads the shadow rate source files into monthly series. |
| `R/point_info.R`, `R/variable_detail.R`, `R/viz.R`, `R/viz_correlation.R`, `R/viz_relationships.R`, `R/plot_style.R` | Charts and colours. |
| `R/app_ui.R`, `R/app_server.R`, `app.R` | The Shiny app. Shiny sources everything in `R/` automatically. |

## How the data is built

- Daily and weekly FRED series are averaged to months by FRED. Quarterly series are carried across the three months of their quarter.
- `yoy_pct` variables are year-over-year percent changes computed from the raw levels. Factor returns are monthly percent returns.
- Where a variable's source is `legacy` (ICE BofA BBB and CCC yields, whose history FRED no longer carries, and the Wilshire 5000, removed from FRED), the values come from the frozen workbook and stop at its end date. These are flagged as stale in `build_issues.csv`.
- `VOL`, `CMS` and `LIQF` are monthly factor returns compounded into an index; the app shows the 12-month change in that index.
- Lags rely on the panel being a complete monthly sequence. The build stops if it is not.

## Data sources and terms

This project is for educational, entertainment and informational purposes only. It is not investment, financial or economic advice, and nothing in it should be used to make decisions with real money. The data and the app come with no warranty of any kind. Use is non-commercial.

| Source | What it provides | Credit |
| --- | --- | --- |
| FRED | Most macro and financial series, plus the NBER recession flag | Federal Reserve Bank of St. Louis |
| Ken French Data Library | Fama-French factors, momentum, short- and long-term reversal | Kenneth R. French, Tuck School of Business at Dartmouth |
| AQR Data Library | Market, size, HML Devil, momentum, quality, betting against beta and time-series momentum factors | AQR Capital Management |
| Global-q | q-factors | Kewei Hou, Chen Xue and Lu Zhang |
| Authors' shock files | 21 monetary policy shock series | Swanson, Acosta-Brennan-Jacobson, Jarocinski-Karadi, Jarocinski, Bauer-Swanson, Lewis, Bu-Rogers-Wu, Boehm-Kroner, Kroencke-Schmeling-Schrimpf |
| Shadow rate files | Krippner and Wu-Xia shadow rates, US | Leo Krippner; Jing Cynthia Wu and Fan Dora Xia |
| Frozen April 2023 workbook | The 3 `legacy` variables listed above | The original providers of each series |
| Robeco | VOL and CMS factors | Robeco |
| Pastor-Stambaugh | Traded liquidity factor | Lubos Pastor and Robert F. Stambaugh |
| Federal Reserve Board | GZ credit spread and excess bond premium (FEDS Notes file) | Favara, Gilchrist, Lewis and Zakrajsek |
| Yahoo Finance | S&P 500 index (^GSPC) | Yahoo Finance and S&P Dow Jones Indices; Yahoo's terms of use apply |

- Full attribution, one row per variable, and the bibliography are in `docs/DATA_SOURCES.md`, `docs/data_sources.csv` and `docs/references.bib`.
- This product uses the FRED® API but is not endorsed or certified by the Federal Reserve Bank of St. Louis.
- Some FRED series come from third parties with their own terms. Check the source listed on the series page on FRED before reusing any of them.
- Every series belongs to its provider. This repository does not claim ownership of any data and does not grant any right to it.
- The repository contains only the processed panel in `data/processed/`. The raw downloads and the frozen workbook are not included. Anyone running the update scripts downloads the data directly from the providers, under their terms.
- If you are a data provider and want a series removed from the processed panel, open an issue and it will be removed.
