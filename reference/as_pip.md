# Convert to PIP format and add class

Convert welfare, weight and (optionally) imputed id vectors to PIP
format from a data.frame

## Usage

``` r
as_pip(
  dt,
  welfare_var,
  weight_var,
  imputation_id_var = NULL,
  pip_type = NULL,
  groupdata_threshold = getOption("pipster.gd_threshold"),
  verbose = getOption("pipster.verbose")
)
```

## Arguments

- dt:

  data.frame with welfare data

- welfare_var:

  character: variable name of welfare vector in dt

- weight_var:

  character: variable name of weight vector in dt

- imputation_id_var:

  character: variable name of imputation ID vector in dt

- pip_type:

  character: One of "md", "id", "gd\_\*". Generally this comes from the
  output of
  [`identify_pip_type()`](https://pip-technical-team.github.io/pipster/reference/identify_pip_type.md)

- groupdata_threshold:

  numeric: threshold to discriminate between micro data an group data.
  Default is 200 observations

- verbose:

  logical: Whether to display important messages about your data or
  query

## Value

data.frame

## Examples

``` r
as_pip(dt = pip_md,
welfare_var = "welfare",
weight_var = "weight") |>
class()
#> ! vectors not sorted
#> → PIP type identified: "md"
#> [1] "pipmd"      "data.table" "data.frame"
```
