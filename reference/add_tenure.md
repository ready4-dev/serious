# Add tenure

add_tenure() is an Add function that updates an object by adding new
values to new or empty fields. Specifically, this function implements an
algorithm to add tenure. The function returns Data (an output object of
multiple potential types).

## Usage

``` r
add_tenure(
  data_xx,
  date_var_1L_chr = "Date",
  dict_by_ctg_1L_chr = FALSE,
  tenure_var_1L_chr = "Tenure",
  uid_var_1L_chr = "UID",
  unit_1L_chr = "year"
)
```

## Arguments

- data_xx:

  Data (an output object of multiple potential types)

- date_var_1L_chr:

  Date variable (a character vector of length one), Default: 'Date'

- dict_by_ctg_1L_chr:

  Dictionary by category (a character vector of length one), Default:
  FALSE

- tenure_var_1L_chr:

  Tenure variable (a character vector of length one), Default: 'Tenure'

- uid_var_1L_chr:

  Unique identifier variable (a character vector of length one),
  Default: 'UID'

- unit_1L_chr:

  Unit (a character vector of length one), Default: 'year'

## Value

Data (an output object of multiple potential types)
