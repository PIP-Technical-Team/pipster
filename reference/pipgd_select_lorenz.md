# Get selected Lorenz curve for distributional stats

Get selected Lorenz curve for distributional stats

## Usage

``` r
pipgd_select_lorenz(
  params = NULL,
  welfare = NULL,
  weight = NULL,
  mean = 1,
  times_mean = 1,
  popshare = NULL,
  povline = ifelse(is.null(popshare), mean * times_mean, NA_real_),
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

- complete:

  logical: If TRUE, returns a list a cumulative returns from previously
  used `get_gd` functions. Default is `FALSE`

## Value

list of values with best lorenz fit for distributional Stats

## Examples

``` r
# Using Lorenz parameters from get_gd_lorenz_params
withr::local_options(pipster.return_complete  = TRUE)
params <- pipgd_validate_lorenz(
  welfare = pip_gd$L,
  weight = pip_gd$P)
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)

params <- pipgd_validate_lorenz(
  params = params,
  complete = TRUE)
#> Error: object 'params' not found
pipgd_select_lorenz(params = params)
#> Error: object 'params' not found

# Using Lorenz parameters from pipgd_validate_lorenz
params <- pipgd_validate_lorenz(
  welfare = pip_gd$L,
  weight = pip_gd$P,
  complete = TRUE)
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)
pipgd_select_lorenz(params = params)
#> Error: object 'params' not found

# Using original vectors

pipgd_select_lorenz(
  welfare = pip_gd$L,
  weight = pip_gd$P)
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)
```
