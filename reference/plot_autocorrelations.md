# Plot autocorrelations

plot_autocorrelations() is a Plot function that plots data.
Specifically, this function implements an algorithm to plot
autocorrelations. The function returns Plot (an output object of
multiple potential types).

## Usage

``` r
plot_autocorrelations(
  data_xx,
  frequency_1L_chr = c("daily", "weekly", "monthly", "quarterly", "yearly"),
  max_1L_int = NULL,
  metrics_chr = make_metric_vars()
)
```

## Arguments

- data_xx:

  Data (an output object of multiple potential types)

- frequency_1L_chr:

  Frequency (a character vector of length one), Default: c("daily",
  "weekly", "monthly", "quarterly", "yearly")

- max_1L_int:

  Maximum (an integer vector of length one), Default: NULL

- metrics_chr:

  Metrics (a character vector), Default: make_metric_vars()

## Value

Plot (an output object of multiple potential types)
