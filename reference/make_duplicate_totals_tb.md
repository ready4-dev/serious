# Make duplicate totals tibble

make_duplicate_totals_tb() is a Make function that creates a new R
object. Specifically, this function implements an algorithm to make
duplicate totals tibble. The function returns Duplicate totals (a
tibble).

## Usage

``` r
make_duplicate_totals_tb(
  data_tb,
  type_1L_chr = c("Category", "Subcategory", "Subdivision", "Discipline")
)
```

## Arguments

- data_tb:

  Data (a tibble)

- type_1L_chr:

  Type (a character vector of length one), Default: c("Category",
  "Subcategory", "Subdivision", "Discipline")

## Value

Duplicate totals (a tibble)
