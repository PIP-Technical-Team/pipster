# Quantile welfare share

`pipgd_quantile_welfare_share` returns the share of welfare held by a
particular quantile. Notice that `pipgd_welfare_share_at` get the share
of welfare held by a particular share of the population. Instead,
`pipgd_quantile_welfare_share` returns the proportion of welfare that
only the specified quantile holds.

## Usage

``` r
pipgd_quantile_welfare_share(
  params = NULL,
  welfare = NULL,
  weight = NULL,
  complete = getOption("pipster.return_complete"),
  lorenz = NULL,
  n = 10,
  popshare = seq(from = 1/n, to = 1, by = 1/n)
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

- complete:

  logical: If TRUE, returns a list a cumulative returns from previously
  used `get_gd` functions. Default is `FALSE`

- lorenz:

  character or NULL. Lorenz curve selected. It could be "lq" for Lorenz
  Quadratic or "lb" for Lorenz Beta

- n:

  numeric scalar for the number of quantiles to be used in `popshare`

- popshare:

  numeric: vector of share of population. Default is
  `seq(from = 1/n, to = 1, by = 1/n)`

## Value

list with welfare shares

## Examples

``` r
pipgd_quantile_welfare_share(welfare = pip_gd$L,
                        weight = pip_gd$P,
                        complete = FALSE)
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)
```
