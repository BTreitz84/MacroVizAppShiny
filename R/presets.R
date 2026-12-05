relationship_presets <- tribble(
  ~name, ~x_var, ~y_var, ~x_lag, ~y_lag,
  "Fed funds rate and inflation", "Federal Funds Rate", "Consumer Price Index", 0, 0,
  "Phillips curve: unemployment and inflation", "Unemployment Rate (U-3)", "Consumer Price Index", 0, 0,
  "Money supply and inflation, 2 years later", "M2 Money Supply", "Consumer Price Index", 24, 0,
  "Oil prices and inflation", "WTI Oil Price", "Consumer Price Index", 2, 0,
  "Inflation expectations and inflation", "Michigan 1yr Inflation Expectation", "Consumer Price Index", 1, 0,
  "Wages and inflation", "Average Hourly Earnings", "Consumer Price Index", 0, 4,
  "Yield curve and unemployment", "10yr minus 3m Spread", "Unemployment Rate (U-3)", 0, 0,
  "Credit spreads and unemployment", "Baa minus 10yr Treasury Spread", "Unemployment Rate (U-3)", 3, 0,
  "Jobless claims and unemployment", "Initial Jobless Claims", "Unemployment Rate (U-3)", 1, 0,
  "Building permits and jobs, over a year later", "Building Permits", "Nonfarm Payrolls", 15, 0,
  "Fear gauge and financial stress", "Volatility Index", "St. Louis Financial Stress Index", 0, 0,
  "The dollar and oil prices", "Trade-Weighted Dollar Index", "WTI Oil Price", 1, 0
)

preset_choices <- function() {
  c("Pick one to try" = "", setNames(relationship_presets$name, relationship_presets$name))
}

preset_selection <- function(preset_name) {
  filter(relationship_presets, name == preset_name)
}
