# Update scenarios tibble

update_scenarios_tb() is an Update function that edits an object, while
preserving core object attributes. Specifically, this function
implements an algorithm to update scenarios tibble. The function returns
Scenarios (a tibble).

## Usage

``` r
update_scenarios_tb(
  scenarios_tb,
  base_case_1L_chr = "Base case",
  base_case_tb = NULL,
  change_var_1L_chr = "Total Cost",
  missing_1L_xx = NULL,
  difference_1L_int = 1L,
  outcomes_chr = "Budget Impact",
  scenario_1L_chr = "Scenario",
  tfmn_fn = NULL
)
```

## Arguments

- scenarios_tb:

  Scenarios (a tibble)

- base_case_1L_chr:

  Base case (a character vector of length one), Default: 'Base case'

- base_case_tb:

  Base case (a tibble), Default: NULL

- change_var_1L_chr:

  Change variable (a character vector of length one), Default: 'Total
  Cost'

- missing_1L_xx:

  Missing length one (an output object of multiple potential types),
  Default: NULL

- difference_1L_int:

  Difference (an integer vector of length one), Default: 1

- outcomes_chr:

  Outcomes (a character vector), Default: 'Budget Impact'

- scenario_1L_chr:

  Scenario (a character vector of length one), Default: 'Scenario'

- tfmn_fn:

  Transformation (a function), Default: NULL

## Value

Scenarios (a tibble)
