# Estimate poverty headcount (FGT0)

Estimate poverty headcount (FGT0)

## Usage

``` r
pipgd_pov_headcount(
  params = NULL,
  welfare = NULL,
  weight = NULL,
  mean = 1,
  times_mean = 1,
  popshare = NULL,
  povline = ifelse(is.null(popshare), mean * times_mean, NA_real_),
  format = c("dt", "list", "atomic"),
  lorenz = NULL,
  complete = getOption("pipster.return_complete")
)
```

## Arguments

- params:

  list of parameters from
  [`pipgd_validate_lorenz()`](https://pip-technical-team.github.io/pipster/reference/pipgd_validate_lorenz.md)

- welfare:

  numeric vector of cumulative share of welfare (income/consumption)

- weight:

  numeric vector of cumulative share of the population

- mean:

  numeric scalar of distribution mean. Default is NULL

- times_mean:

  numeric factor that multiplies the mean to create a relative
  povertyline. Default is 1

- popshare:

  numeric: range (0,1). Share of population. Provide share of population
  instead of poverty line

- povline:

  numeric: value of poverty line. Default is the `mean` value

- format:

  character: either "dt" for data.table, "list" or "atomic" for a single
  numeric vector, whose names are corresponding selected Lorenz for each
  value. Default is "dt"

- lorenz:

  character or NULL. Lorenz curve selected. It could be "lq" for Lorenz
  Quadratic or "lb" for Lorenz Beta

- complete:

  logical: If TRUE, returns a list a cumulative returns from previously
  used `get_gd` functions. Default is `FALSE`

## Value

list of numeric vector. Check `format` argument

## Examples

``` r
pipgd_pov_headcount(
welfare = pip_gd$L,
weight  = pip_gd$P,
mean = 109.90,
povline = 89,
complete = FALSE)
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)
# Return data.table
pipgd_pov_headcount(
welfare = pip_gd$L,
weight = pip_gd$P,
povline = c(.5, 1, 2, 3),
complete = FALSE)
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)

# Return list
pipgd_pov_headcount(
welfare = pip_gd$L,
weight = pip_gd$P,
povline = c(.5, 1, 2, 3),
format = "list")
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)

# Return list complete
pipgd_pov_headcount(
welfare = pip_gd$L,
weight = pip_gd$P,
povline = c(.5, 1, 2, 3),
format = "list",
complete = TRUE)
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)

# Return data.table
pipgd_pov_headcount(
welfare = pip_gd$L,
weight = pip_gd$P,
povline = c(.5, 1, 2, 3),
format = "atomic",
complete = FALSE)
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)
```
