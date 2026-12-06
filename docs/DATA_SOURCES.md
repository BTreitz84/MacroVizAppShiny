# Data sources and references

Every variable in the app, where it comes from and which paper to cite for it.

- `docs/data_sources.csv`: one row per variable (154 variables plus the NBER recession flag): provider, original title, units, frequency, URL, citation keys, and an origin status.
- `docs/references.bib`: BibTeX entries for every citation key used in the table.
- `config/source_references.csv`: the hand-written mapping from source and series to provider, citation and status. Edit this file, not the CSV in `docs/`.
- Rebuild with `source("scripts/build_source_compendium.R")`. It asks the FRED API for the release and provider of each FRED series and stops if a citation key is missing from the `.bib` file.

Origin status:

- **verified**: checked against the data file itself, the paper's PDF in the literature folder, or the FRED API.
- **probable**: inferred from names or from project notes, not confirmed against a source document. Treat the citation as a suggestion until checked.
- **unknown**: no source found.

Retrieval: FRED, Ken French, AQR, Global-q, Robeco, the Pastor-Stambaugh liquidity file, the Fed Board excess bond premium file and Yahoo Finance are downloaded by the update scripts (the FRED provenance was retrieved on 5 December 2026). The shock and shadow rate files and the frozen workbook were copied from local folders; their file names and md5 sums are in `data/raw/shocks/` and `data/raw/shadow_rates/` (not in git).

## 1. FRED and the NBER recession flag (101 series)

Downloaded through the FRED API (Federal Reserve Bank of St. Louis, `\cite{fred}`). Each series is attributed to its original provider; the provider is recorded per series in `data_sources.csv`. Providers and number of series: Board of Governors of the Federal Reserve System 33, Bureau of Labor Statistics 17, Bureau of Economic Analysis 11, Federal Reserve Bank of St. Louis 9, Federal Reserve Bank of Cleveland 4, Census Bureau 4, Indiana Business Research Center 3, Federal Reserve Bank of Chicago 2, Moody's 2, Census Bureau with the Department of Housing and Urban Development 2, University of Michigan 2, and one each from Baker-Bloom-Davis, Cboe, Freddie Mac, S&P Dow Jones Indices, the Treasury Fiscal Service, the Employment and Training Administration and the Energy Information Administration.

- The NBER recession flag is `USREC` on FRED.
- The eight BBK series (`BBKMGDP`, `BBKMCOIX`, `BBKMLEIX`, `BBKMCY`, `BBKMIR`, `BBKMCLA`, `BBKMCLE`, `BBKMTRD`) are the Brave-Butters-Kelley index and its components; cite `brave2019`.
- Some series come from third parties with their own terms. Check the series page on FRED before reusing them.
- The currency series are all quoted as foreign currency per US dollar. FRED publishes the Euro, Pound and Australian Dollar the other way round, so the build inverts them before taking the year-over-year change.

## 2. Equity factors

| Variable group | Provider | Cite |
| --- | --- | --- |
| Fama-French market, size, value, profitability, investment, risk-free | Kenneth R. French Data Library | Fama and French (2015); French Data Library |
| Momentum | Kenneth R. French Data Library | Carhart (1997), probable |
| Short- and long-term reversal | Kenneth R. French Data Library | Data library only (source confirmed by you); no separate paper cited |
| AQR market, size, momentum, quality minus junk | AQR Capital Management (Quality-Minus-Junk-Factors-Monthly) | Asness, Frazzini and Pedersen (2019) |
| AQR HML Devil | AQR Capital Management | Asness and Frazzini (2013) |
| AQR betting against beta | AQR Capital Management | Frazzini and Pedersen (2014) |
| AQR time series momentum | AQR Capital Management | Moskowitz, Ooi and Pedersen (2012), probable |
| q-factors (market, size, investment, profitability) | Global-q | Hou, Xue and Zhang (2015), probable |
| q-factors expected growth | Global-q | Hou, Mo, Xue and Zhang (2021), probable |
| VOL (low-volatility factor) and CMS (conservative minus speculative) | Robeco data set "Volatility-sorted portfolios" | Blitz and van Vliet (2007, 2018) |
| LIQF (traded liquidity factor LIQ_V) | Pastor-Stambaugh liquidity file (Wharton) | Pastor and Stambaugh (2003) |
| GZ credit spread and excess bond premium | Federal Reserve Board, FEDS Note file ebp_csv.csv | Favara, Gilchrist, Lewis and Zakrajsek (2016); Gilchrist and Zakrajsek (2012) |
| S&P 500 price index | Yahoo Finance, ^GSPC daily closes averaged to months | S&P Dow Jones Indices; Yahoo Finance terms apply |

## 3. Monetary policy shocks (21 series)

Event-level series from the authors' files, summed by month with zeros between a series' first and last event month (see the README). Source folder: the one named in `config/shock_source_folder.txt`.

| Series | Source file | Cite | Status |
| --- | --- | --- | --- |
| Swanson FFR, forward guidance, LSAP factors | Swanson UMP.xlsx | Swanson (2021) | verified |
| Nakamura-Steinsson policy news | ABJ-2024-monetary-policy-surprises.xlsx | Nakamura and Steinsson (2018); Acosta, Brennan and Jacobson (2024) | verified |
| Jarocinski-Karadi monetary policy and central bank information (median) | shocks_fed_jk_t.csv | Jarocinski and Karadi (2020) | probable |
| Jarocinski shocks u1 to u4 (basis points) | Jarocinski 2020_A.csv | Jarocinski (2024) | verified |
| Bauer-Swanson MPS and orthogonalised MPS | monetary-policy-surprises-data.xlsx | Bauer and Swanson (2023) | verified |
| Lewis fed funds, forward guidance, asset purchase, Fed information | Announcement Shocks.xlsx | Lewis (2025) | verified |
| Bu-Rogers-Wu | brw-shock-series.csv | Bu, Rogers and Wu (2021) | verified |
| Boehm-Kroner non-yield | Boehm_Kroner_NonYieldShock.xlsx | Boehm and Kroner (2025) | verified |
| RiskShift SR, LR, RS | RISKSHIFT_DATA.xls | Kroencke, Schmeling and Schrimpf (2021) | verified |

## 4. Shadow rates (2 series)

| Series | Source file | Cite | Status |
| --- | --- | --- | --- |
| Krippner shadow rate, US (monthly average) | SSR_Estimates_20250730.xlsx | Krippner (2013, 2015); LJKmfa.com | verified |
| Wu-Xia shadow rate, US (Jan 1990 to Jun 2023) | shadowrate_US.xls | Wu and Xia (2016) | probable |

## 5. Frozen April 2023 workbook (3 variables)

Only three variables still come from the workbook. All are marked "stale" in the build issues.

| Variable | Origin | Status |
| --- | --- | --- |
| BBB yield, CCC yield | ICE BofA via FRED. Series ids not recorded; candidates BAMLC0A4CBBBEY and BAMLH0A3HYCEY. FRED now holds only the last three years, so the workbook history is kept | verified (provider) |
| Wilshire 5000 returns | Wilshire Associates via FRED (no longer on FRED). Kept as is; the S&P 500 price index was added alongside it | verified (provider) |

## Changes to the workbook variables

- **Moved to live downloads:** BBK components (FRED, as published), VOL and CMS (Robeco, now to Dec 2024), LIQF (Pastor-Stambaugh, now to Dec 2025).
- **VOL, CMS and LIQF definition:** the workbook values are the 12-month change in the cumulative value of $1 invested in the factor (monthly returns compounded into an index, then the 12-month difference). The build reproduces this from the monthly returns. It is labelled "12-month change in cumulative return index".
- **Removed:** the Stambaugh and Yuan mispricing factors (5) and the 11 anomaly spreads. The authors' files end in Dec 2016 and are no longer updated, and the workbook's Jan to Nov 2017 values were artifacts (zero returns assumed).

## Open questions

- **BBB, CCC and Wilshire**: the FRED series ids were never recorded; the provider rests on your statement.
- **Jarocinski-Karadi, Bu-Rogers-Wu, Wu-Xia files**: they have no readme. The JK attribution rests on the file name; Wu-Xia on the file names and your pointer.
- **Jarocinski (2024)**: only the volume (144) and article number (103548) are recorded; the DOI is not.
- **Brave, Butters and Kelley (2019)**: the volume is not recorded.
- **Blitz and van Vliet (2018)**: the issue number is not confirmed.
- **GZ spread and EBP**: the page does not state the unit (percentage points assumed, marked unverified). The Board revises the whole history each month, so values can change between updates.
- **Yahoo Finance**: its terms of use restrict redistribution of its data. The S&P 500 series is derived from it and is part of the processed panel in this repository.
- **Software** (R packages) is not included in this compendium.

## References

Acosta, M., Brennan, C. M. and Jacobson, M. M. (2024). Constructing high-frequency monetary policy surprises from SOFR futures. *Economics Letters*, 242, 111873. https://doi.org/10.1016/j.econlet.2024.111873

AQR Capital Management. Data Sets. https://www.aqr.com/Insights/Datasets

Asness, C. and Frazzini, A. (2013). The devil in HML's details. *Journal of Portfolio Management*, 39(4), 49-68.

Asness, C. S., Frazzini, A. and Pedersen, L. H. (2019). Quality minus junk. *Review of Accounting Studies*, 24(1), 34-112.

Bauer, M. D. and Swanson, E. T. (2023). A reassessment of monetary policy surprises and high-frequency identification. In *NBER Macroeconomics Annual 2022*, vol. 37, 87-155. University of Chicago Press.

Blitz, D. C. and van Vliet, P. (2007). The volatility effect: Lower risk without lower return. *Journal of Portfolio Management*, 34(1), 102-113.

Blitz, D. C. and van Vliet, P. (2018). The conservative formula: Quantitative investing made easy. *Journal of Portfolio Management*, 44, 24-38. (Issue number not confirmed.)

Boehm, C. E. and Kroner, T. N. (2025). Monetary policy without moving interest rates: The Fed non-yield shock. NBER Working Paper 32636 (June 2024, revised September 2025).

Brave, S. A., Butters, R. A. and Kelley, D. (2019). A new "big data" index of U.S. economic activity. *Economic Perspectives*, 2019(1), Federal Reserve Bank of Chicago. https://www.chicagofed.org/publications/economic-perspectives/2019/1

Bu, C., Rogers, J. and Wu, W. (2021). A unified measure of Fed monetary policy shocks. *Journal of Monetary Economics*, 118, 331-349.

Carhart, M. M. (1997). On persistence in mutual fund performance. *Journal of Finance*, 52(1), 57-82.

Fama, E. F. and French, K. R. (2015). A five-factor asset pricing model. *Journal of Financial Economics*, 116(1), 1-22.

Favara, G., Gilchrist, S., Lewis, K. F. and Zakrajsek, E. (2016). Updating the recession risk and the excess bond premium. FEDS Notes, Board of Governors of the Federal Reserve System, 6 October 2016. https://doi.org/10.17016/2380-7172.1836

Federal Reserve Bank of St. Louis. FRED, Federal Reserve Economic Data. https://fred.stlouisfed.org

Frazzini, A. and Pedersen, L. H. (2014). Betting against beta. *Journal of Financial Economics*, 111(1), 1-25.

French, K. R. Data Library. Tuck School of Business at Dartmouth. https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html

Gilchrist, S. and Zakrajsek, E. (2012). Credit spreads and business cycle fluctuations. *American Economic Review*, 102(4), 1692-1720.

Gurkaynak, R. S., Sack, B. and Swanson, E. T. (2005). Do actions speak louder than words? The response of asset prices to monetary policy actions and statements. *International Journal of Central Banking*, 1(1), 55-93. (Not used for a series in the app; the GSS series were dropped.)

Hou, K., Mo, H., Xue, C. and Zhang, L. (2021). An augmented q-factor model with expected growth. *Review of Finance*, 25(1), 1-41.

Hou, K., Xue, C. and Zhang, L. (2015). Digesting anomalies: An investment approach. *Review of Financial Studies*, 28(3), 650-705.

Hou, K., Xue, C. and Zhang, L. The q-factors data library. http://global-q.org/factors.html

Jarocinski, M. (2024). Estimating the Fed's unconventional policy shocks. *Journal of Monetary Economics*, 144, article 103548.

Jarocinski, M. and Karadi, P. (2020). Deconstructing monetary policy surprises: The role of information shocks. *American Economic Journal: Macroeconomics*, 12(2), 1-43.

Krippner, L. (2013). Measuring the stance of monetary policy in zero lower bound environments. *Economics Letters*, 118(1), 135-138.

Krippner, L. (2015). *Zero Lower Bound Term Structure Modeling: A Practitioner's Guide*. Palgrave Macmillan.

Krippner, L. Shadow short rate estimates and documentation. https://www.ljkmfa.com

Kroencke, T. A., Schmeling, M. and Schrimpf, A. (2021). The FOMC risk shift. *Journal of Monetary Economics*, 120, 21-39.

Lewis, D. J. (2025). Announcement-specific decompositions of unconventional monetary policy shocks and their effects. *Review of Economics and Statistics*, 107(4), 1086-1103. MIT Press.

Moskowitz, T. J., Ooi, Y. H. and Pedersen, L. H. (2012). Time series momentum. *Journal of Financial Economics*, 104(2), 228-250.

Nakamura, E. and Steinsson, J. (2018). High-frequency identification of monetary non-neutrality: The information effect. *Quarterly Journal of Economics*, 133(3), 1283-1330.

Pastor, L. and Stambaugh, R. F. (2003). Liquidity risk and expected stock returns. *Journal of Political Economy*, 111(3), 642-685.

Pastor, L. and Stambaugh, R. F. Liquidity factor data, 1962-2014. https://faculty.wharton.upenn.edu/wp-content/uploads/2015/04/liq_data_1962_2014.txt

Robeco. Data sets: Volatility-sorted portfolios. https://www.robeco.com/en-uk/insights/2022/04/data-sets-volatility-sorted-portfolios

Swanson, E. T. (2021). Measuring the effects of Federal Reserve forward guidance and asset purchases on financial markets. *Journal of Monetary Economics*, 118, 32-53.

Wu, J. C. and Xia, F. D. (2016). Measuring the macroeconomic impact of monetary policy at the zero lower bound. *Journal of Money, Credit and Banking*, 48(2-3), 253-291.

Wu, J. C. and Xia, F. D. (2020). Negative interest rate policy and the yield curve. *Journal of Applied Econometrics*, 35(6), 653-672.

Yahoo Finance. S&P 500 index (^GSPC), historical data. https://finance.yahoo.com/quote/%5EGSPC
