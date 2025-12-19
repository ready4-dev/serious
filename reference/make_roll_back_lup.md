# Make roll back lookup table

make_roll_back_lup() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make roll back
lookup table. The function returns Roll back (a lookup table).

## Usage

``` r
make_roll_back_lup(data_xx, groupings_chr, values_chr, minimum_1L_int = 10L)
```

## Arguments

- data_xx:

  Data (an output object of multiple potential types)

- groupings_chr:

  Groupings (a character vector)

- values_chr:

  Values (a character vector)

- minimum_1L_int:

  Minimum (an integer vector of length one), Default: 10

## Value

Roll back (a lookup table)
