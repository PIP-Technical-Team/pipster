# Convert vectors to microdata data PIP format

Convert vectors to microdata data PIP format

## Usage

``` r
convert_to_pip_md(
  dt,
  welfare_var,
  imputation_id_var,
  verbose = getOption("pipster.verbose")
)
```

## Arguments

- dt:

  data.frame with welfare data

- welfare_var:

  character: variable name of welfare vector in dt

- imputation_id_var:

  character: variable name of imputation ID vector in dt

- verbose:

  logical: Whether to display important messages about your data or
  query

## Value

dataframe
