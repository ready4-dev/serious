# Plot lags

plot_lags() is a Plot function that plots data. Specifically, this
function implements an algorithm to plot lags. The function returns Plot
(an output object of multiple potential types).

## Usage

``` r
plot_lags(
  data_xx,
  arrow_1L_lgl = F,
  frequency_1L_chr = c("daily", "weekly", "monthly", "quarterly", "yearly"),
  key_totals_ls = NULL,
  key_vars_chr = character(0),
  lags_int = integer(0),
  metrics_chr = make_metric_vars(),
  period_1L_chr = NULL,
  prefix_1L_chr = "Lagged ",
  type_1L_chr = c("path", "point"),
  ...
)
```

## Arguments

- data_xx:

  Data (an output object of multiple potential types)

- arrow_1L_lgl:

  Arrow (a logical vector of length one), Default: F

- frequency_1L_chr:

  Frequency (a character vector of length one), Default: c("daily",
  "weekly", "monthly", "quarterly", "yearly")

- key_totals_ls:

  Key totals (a list), Default: NULL

- key_vars_chr:

  Key variables (a character vector), Default: character(0)

- lags_int:

  Lags (an integer vector), Default: integer(0)

- metrics_chr:

  Metrics (a character vector), Default: make_metric_vars()

- period_1L_chr:

  Period (a character vector of length one), Default: NULL

- prefix_1L_chr:

  Prefix (a character vector of length one), Default: 'Lagged '

- type_1L_chr:

  Type (a character vector of length one), Default: c("path", "point")

- ...:

  Additional arguments

## Value

Plot (an output object of multiple potential types)
