# Add cumulatives

add_cumulatives() is an Add function that updates an object by adding
new values to new or empty fields. Specifically, this function
implements an algorithm to add cumulatives. The function returns Data
(an output object of multiple potential types).

## Usage

``` r
add_cumulatives(
  data_xx,
  metrics_chr,
  arrange_by_1L_chr = character(0),
  dict_by_ctg_1L_chr = FALSE,
  group_by_1L_chr = character(0),
  prefix_1L_chr = "Cumulative",
  starting_dbl = 0
)
```

## Arguments

- data_xx:

  Data (an output object of multiple potential types)

- metrics_chr:

  Metrics (a character vector)

- arrange_by_1L_chr:

  Arrange by (a character vector of length one), Default: character(0)

- dict_by_ctg_1L_chr:

  Dictionary by category (a character vector of length one), Default:
  FALSE

- group_by_1L_chr:

  Group by (a character vector of length one), Default: character(0)

- prefix_1L_chr:

  Prefix (a character vector of length one), Default: 'Cumulative'

- starting_dbl:

  Starting (a double vector), Default: 0

## Value

Data (an output object of multiple potential types)
