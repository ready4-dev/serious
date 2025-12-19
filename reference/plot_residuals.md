# Plot residuals

plot_residuals() is a Plot function that plots data. Specifically, this
function implements an algorithm to plot residuals. The function returns
Residuals (a plot).

## Usage

``` r
plot_residuals(
  ts_models_ls = make_ts_models_ls(),
  var_1L_chr,
  model_1L_chr = "ARIMA",
  type_1L_chr = "innovation",
  ...
)
```

## Arguments

- ts_models_ls:

  Time series models (a list), Default: make_ts_models_ls()

- var_1L_chr:

  Variable (a character vector of length one)

- model_1L_chr:

  Model (a character vector of length one), Default: 'ARIMA'

- type_1L_chr:

  Type (a character vector of length one), Default: 'innovation'

- ...:

  Additional arguments

## Value

Residuals (a plot)
