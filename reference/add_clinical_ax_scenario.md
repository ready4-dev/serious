# Add clinical assessment scenario

add_clinical_ax_scenario() is an Add function that updates an object by
adding new values to new or empty fields. Specifically, this function
implements an algorithm to add clinical assessment scenario. The
function returns Partial (a tibble).

## Usage

``` r
add_clinical_ax_scenario(
  partial_tb,
  base_case_tb,
  data_tb,
  filter_cdn_1L_chr,
  scenario_1L_xx = NULL,
  scenarios_xx = NULL,
  uids_xx = NULL,
  unit_1L_chr = "Appointments"
)
```

## Arguments

- partial_tb:

  Partial (a tibble)

- base_case_tb:

  Base case (a tibble)

- data_tb:

  Data (a tibble)

- filter_cdn_1L_chr:

  Filter condition (a character vector of length one)

- scenario_1L_xx:

  Scenario length one (an output object of multiple potential types),
  Default: NULL

- scenarios_xx:

  Scenarios (an output object of multiple potential types), Default:
  NULL

- uids_xx:

  Unique identifiers (an output object of multiple potential types),
  Default: NULL

- unit_1L_chr:

  Unit (a character vector of length one), Default: 'Appointments'

## Value

Partial (a tibble)
