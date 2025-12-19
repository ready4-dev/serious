# Make training dataset

make_training_ds() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make training
dataset. The function returns Training (a tsibble).

## Usage

``` r
make_training_ds(data_tsb, index_1L_chr = "Date", test_1L_int = integer(0))
```

## Arguments

- data_tsb:

  Data (a tsibble)

- index_1L_chr:

  Index (a character vector of length one), Default: 'Date'

- test_1L_int:

  Test (an integer vector of length one), Default: integer(0)

## Value

Training (a tsibble)
