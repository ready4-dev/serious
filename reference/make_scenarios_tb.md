# Make scenarios tibble

make_scenarios_tb() is a Make function that creates a new R object.
Specifically, this function implements an algorithm to make scenarios
tibble. The function returns Scenarios (a tibble).

## Usage

``` r
make_scenarios_tb(
  base_case_tb,
  data_tb,
  scenarios_xx,
  add_cumulatives_1L_lgl = F,
  add_fn = NULL,
  data_filter_1L_chr = character(0),
  extra_costs_1L_chr = character(0),
  group_by_1L_chr = "UID",
  new_filter_1L_chr = character(0),
  prefix_1L_chr = "",
  suffix_1L_chr = "",
  uids_xx = NULL,
  unit_1L_chr = "Appointments"
)
```

## Arguments

- base_case_tb:

  Base case (a tibble)

- data_tb:

  Data (a tibble)

- scenarios_xx:

  Scenarios (an output object of multiple potential types)

- add_cumulatives_1L_lgl:

  Add cumulatives (a logical vector of length one), Default: F

- add_fn:

  Add (a function), Default: NULL

- data_filter_1L_chr:

  Data filter (a character vector of length one), Default: character(0)

- extra_costs_1L_chr:

  Extra costs (a character vector of length one), Default: character(0)

- group_by_1L_chr:

  Group by (a character vector of length one), Default: 'UID'

- new_filter_1L_chr:

  New filter (a character vector of length one), Default: character(0)

- prefix_1L_chr:

  Prefix (a character vector of length one), Default: ”

- suffix_1L_chr:

  Suffix (a character vector of length one), Default: ”

- uids_xx:

  Unique identifiers (an output object of multiple potential types),
  Default: NULL

- unit_1L_chr:

  Unit (a character vector of length one), Default: 'Appointments'

## Value

Scenarios (a tibble)
