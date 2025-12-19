# Add sampled records

add_sampled_records() is an Add function that updates an object by
adding new values to new or empty fields. Specifically, this function
implements an algorithm to add sampled records. The function returns
Dataset (a tibble).

## Usage

``` r
add_sampled_records(ds_tb, seed_lup, uid_var_nm_1L_chr = "Client ID")
```

## Arguments

- ds_tb:

  Dataset (a tibble)

- seed_lup:

  Seed (a lookup table)

- uid_var_nm_1L_chr:

  Unique identifier variable name (a character vector of length one),
  Default: 'Client ID'

## Value

Dataset (a tibble)
