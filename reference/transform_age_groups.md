# Transform age groups

transform_age_groups() is a Transform function that edits an object in
such a way that core object attributes - e.g. shape, dimensions,
elements, type - are altered. Specifically, this function implements an
algorithm to transform age groups. The function returns Data (a tibble).

## Usage

``` r
transform_age_groups(
  data_tb,
  age_bands_lup,
  index_1L_chr,
  key_vars_chr = character(0),
  names_from_1L_chr,
  age_group_var_1L_chr = "AgeGroup",
  do_not_group_chr = character(0),
  rename_to_1L_chr = character(0),
  strict_1L_lgl = TRUE,
  values_to_1L_chr = "Value"
)
```

## Arguments

- data_tb:

  Data (a tibble)

- age_bands_lup:

  Age bands (a lookup table)

- index_1L_chr:

  Index (a character vector of length one)

- key_vars_chr:

  Key variables (a character vector), Default: character(0)

- names_from_1L_chr:

  Names from (a character vector of length one)

- age_group_var_1L_chr:

  Age group variable (a character vector of length one), Default:
  'AgeGroup'

- do_not_group_chr:

  Do not group (a character vector), Default: character(0)

- rename_to_1L_chr:

  Rename to (a character vector of length one), Default: character(0)

- strict_1L_lgl:

  Strict (a logical vector of length one), Default: TRUE

- values_to_1L_chr:

  Values to (a character vector of length one), Default: 'Value'

## Value

Data (a tibble)
