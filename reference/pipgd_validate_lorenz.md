# Check validity of Lorenz Curve

Check validity of Lorenz Curve

## Usage

``` r
pipgd_validate_lorenz(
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

  list of parameters from `pipgd_validate_lorenz()`

- welfare:

  numeric vector of cumulative share of welfare (income/consumption)

- weight:

  numeric vector of cumulative share of the population

- mean:

  numeric: welfare mean of distribution.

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

list of distributional validity of each Lorenz model

## Examples

``` r
# Using Lorenz parameters from pipgd_validate_lorenz
 res <-
pipgd_params(welfare = pip_gd$L,
             weight = pip_gd$P) |>
  pipgd_validate_lorenz() |>
  pipgd_select_lorenz()
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)

# Using welfare and population vecotrs
res2 <- pipgd_select_lorenz(welfare = pip_gd$L,
                            weight = pip_gd$P)
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)
identical(res, res2)
#> Error: object 'res' not found
```
