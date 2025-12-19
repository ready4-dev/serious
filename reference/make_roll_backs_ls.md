# Make roll backs list

make_roll_backs_ls() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make roll backs
list. The function returns Roll backs (a list).

## Usage

``` r
make_roll_backs_ls(
  data_xx,
  groupings_chr,
  exclude_chr = character(0),
  minimum_1L_int = 10L
)
```

## Arguments

- data_xx:

  Data (an output object of multiple potential types)

- groupings_chr:

  Groupings (a character vector)

- exclude_chr:

  Exclude (a character vector), Default: character(0)

- minimum_1L_int:

  Minimum (an integer vector of length one), Default: 10

## Value

Roll backs (a list)
