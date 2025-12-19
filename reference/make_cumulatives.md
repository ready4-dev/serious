# Make cumulatives

make_cumulatives() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make cumulatives.
The function returns Cumulatives (a character vector).

## Usage

``` r
make_cumulatives(
  prefix_1L_chr = "Cumulative",
  separation_after_dbl = numeric(0)
)
```

## Arguments

- prefix_1L_chr:

  Prefix (a character vector of length one), Default: 'Cumulative'

- separation_after_dbl:

  Separation after (a double vector), Default: numeric(0)

## Value

Cumulatives (a character vector)
