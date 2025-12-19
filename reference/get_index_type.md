# Get index type

get_index_type() is a Get function that extracts data from an object.
Specifically, this function implements an algorithm to get index type.
The function returns Index type (a character vector of length one).

## Usage

``` r
get_index_type(data_tsb, index_1L_chr = character(0))
```

## Arguments

- data_tsb:

  Data (a tsibble)

- index_1L_chr:

  Index (a character vector of length one), Default: character(0)

## Value

Index type (a character vector of length one)
