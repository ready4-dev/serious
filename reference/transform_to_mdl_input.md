# Transform to model input

transform_to_mdl_input() is a Transform function that edits an object in
such a way that core object attributes - e.g. shape, dimensions,
elements, type - are altered. Specifically, this function implements an
algorithm to transform to model input. The function returns Data (a
tsibble).

## Usage

``` r
transform_to_mdl_input(
  data_xx,
  ts_models_ls = make_ts_models_ls(),
  force_min_ls = NULL
)
```

## Arguments

- data_xx:

  Data (an output object of multiple potential types)

- ts_models_ls:

  Time series models (a list), Default: make_ts_models_ls()

- force_min_ls:

  Force minimum (a list), Default: NULL

## Value

Data (a tsibble)
