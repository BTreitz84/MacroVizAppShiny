test_that("parse_era_breaks accepts sensible input and sorts it", {
  expect_equal(parse_era_breaks("1971, 1983, 2008, 2020"), c(1971, 1983, 2008, 2020))
  expect_equal(parse_era_breaks("2008 1979;1990"), c(1979, 1990, 2008))
  expect_equal(parse_era_breaks("1980,1980"), 1980)
})

test_that("parse_era_breaks rejects nonsense", {
  expect_null(parse_era_breaks(""))
  expect_null(parse_era_breaks("abc"))
  expect_null(parse_era_breaks("1971, nineteen"))
  expect_null(parse_era_breaks("1850"))
  expect_null(parse_era_breaks(paste(1930 + 0:10 * 5, collapse = ",")))
})

test_that("era labels cover every period once", {
  expect_equal(era_labels(c(1971, 1983, 2008)), c("Before 1971", "1971 to 1982", "1983 to 2007", "2008 on"))
  expect_equal(era_labels(1980), c("Before 1980", "1980 on"))
})

test_that("assign_era puts break years into the later era", {
  dates <- as.Date(c("1970-12-01", "1971-01-01", "1982-12-01", "1983-01-01", "2030-06-01"))
  eras <- assign_era(dates, c(1971, 1983))
  expect_equal(as.character(eras), c("Before 1971", "1971 to 1982", "1971 to 1982", "1983 on", "1983 on"))
  expect_equal(levels(eras), c("Before 1971", "1971 to 1982", "1983 on"))
})

test_that("era colours are distinct decade colours, one per era", {
  colours <- era_colours(c(1971, 1983, 2008, 2020))
  expect_equal(names(colours), era_labels(c(1971, 1983, 2008, 2020)))
  expect_equal(anyDuplicated(colours), 0)
  expect_true(all(colours %in% decade_colours))
})

test_that("plot_by_era builds in both colour modes", {
  pair <- prepare_pair(leading_panel(3), "x_series", "y_series")
  for (mode in c("light", "dark")) {
    plot <- plot_by_era(pair, c(2003, 2007), "x", "y", mode = mode, correlation_method = "spearman")
    expect_s3_class(plot, "ggplot")
    expect_no_warning(ggplot2::ggplot_build(plot))
  }
})
