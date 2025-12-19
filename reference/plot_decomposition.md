# Plot decomposition

plot_decomposition() is a Plot function that plots data. Specifically,
this function implements an algorithm to plot decomposition. The
function returns Plot (an output object of multiple potential types).

## Usage

``` r
plot_decomposition(
  data_xx,
  colours_chr = c("gray", "#D55E00"),
  frequency_1L_chr = c("daily", "weekly", "monthly", "quarterly", "yearly"),
  key_totals_ls = NULL,
  key_vars_chr = character(0),
  metrics_chr = make_metric_vars(),
  what_1L_chr = c("all", "adjusted", "trend"),
  x_label_1L_chr = ""
)
```

## Arguments

- data_xx:

  Data (an output object of multiple potential types)

- colours_chr:

  Colours (a character vector), Default: c("gray", "#D55E00")

- frequency_1L_chr:

  Frequency (a character vector of length one), Default: c("daily",
  "weekly", "monthly", "quarterly", "yearly")

- key_totals_ls:

  Key totals (a list), Default: NULL

- key_vars_chr:

  Key variables (a character vector), Default: character(0)

- metrics_chr:

  Metrics (a character vector), Default: make_metric_vars()

- what_1L_chr:

  What (a character vector of length one), Default: c("all", "adjusted",
  "trend")

- x_label_1L_chr:

  X label (a character vector of length one), Default: ”

## Value

Plot (an output object of multiple potential types)
