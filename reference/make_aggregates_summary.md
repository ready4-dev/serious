# Make aggregates summary

make_aggregates_summary() is a Make function that creates a new R
object. Specifically, this function implements an algorithm to make
aggregates summary. The function returns Summary (a list).

## Usage

``` r
make_aggregates_summary(
  data_tb,
  include_1L_chr,
  extras_chr = character(0),
  select_chr = character(0),
  item_1L_chr = "Item",
  subdivision_1L_chr = c("Subdivision", "Discipline")
)
```

## Arguments

- data_tb:

  Data (a tibble)

- include_1L_chr:

  Include (a character vector of length one)

- extras_chr:

  Extras (a character vector), Default: character(0)

- select_chr:

  Select (a character vector), Default: character(0)

- item_1L_chr:

  Item (a character vector of length one), Default: 'Item'

- subdivision_1L_chr:

  Subdivision (a character vector of length one), Default:
  c("Subdivision", "Discipline")

## Value

Summary (a list)
