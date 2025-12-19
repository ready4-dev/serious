# Update with imputed

update_with_imputed() is an Update function that edits an object, while
preserving core object attributes. Specifically, this function
implements an algorithm to update with imputed. The function returns
Data (an output object of multiple potential types).

## Usage

``` r
update_with_imputed(
  data_xx,
  impute_ls,
  lup_ls,
  args_ls = (list(NULL)),
  fns_ls = list(sample)
)
```

## Arguments

- data_xx:

  Data (an output object of multiple potential types)

- impute_ls:

  Impute (a list)

- lup_ls:

  Lookup table list (a list of lookup tables)

- args_ls:

  Arguments (a list), Default: ( list(NULL)

- fns_ls:

  Functions (a list), Default: list(sample)

## Value

Data (an output object of multiple potential types)
