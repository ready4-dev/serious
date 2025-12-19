# Make age bands lookup table

make_age_bands_lup() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make age bands
lookup table. The function returns Age bands (a lookup table).

## Usage

``` r
make_age_bands_lup(
  bands_chr,
  values_ls,
  fractions_ls = NULL,
  type_1L_chr = "by_year"
)
```

## Arguments

- bands_chr:

  Bands (a character vector)

- values_ls:

  Values (a list)

- fractions_ls:

  Fractions (a list), Default: NULL

- type_1L_chr:

  Type (a character vector of length one), Default: 'by_year'

## Value

Age bands (a lookup table)
