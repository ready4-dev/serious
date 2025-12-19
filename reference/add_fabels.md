# Add fabels

add_fabels() is an Add function that updates an object by adding new
values to new or empty fields. Specifically, this function implements an
algorithm to add fabels. The function returns Time series models (a
list).

## Usage

``` r
add_fabels(
  ts_models_ls,
  data_xx = NULL,
  periods_1L_int = integer(0),
  type_1L_chr = c("empirical", "scenario")
)
```

## Arguments

- ts_models_ls:

  Time series models (a list)

- data_xx:

  Data (an output object of multiple potential types), Default: NULL

- periods_1L_int:

  Periods (an integer vector of length one), Default: integer(0)

- type_1L_chr:

  Type (a character vector of length one), Default: c("empirical",
  "scenario")

## Value

Time series models (a list)
