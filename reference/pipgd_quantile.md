# Get quantile at specified shared of population

`pipgd_quantile` returns the quantile (i.e., monetary value) that
corresponds to shared of the population that lives below that threshold.

## Usage

``` r
pipgd_quantile(
  params = NULL,
  welfare = NULL,
  weight = NULL,
  n = 10,
  popshare = seq(from = 1/n, to = 1, by = 1/n),
  mean = 1,
  complete = getOption("pipster.return_complete"),
  lorenz = NULL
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

- n:

  numeric scalar for the number of quantiles to be used in `popshare`

- popshare:

  numeric: vector of share of population. Default is
  `seq(from = 1/n, to = 1, by = 1/n)`

- mean:

  numeric: welfare mean of distribution.

- complete:

  logical: If TRUE, returns a list a cumulative returns from previously
  used `get_gd` functions. Default is `FALSE`

- lorenz:

  character or NULL. Lorenz curve selected. It could be "lq" for Lorenz
  Quadratic or "lb" for Lorenz Beta

## Value

vector of quantiles

## Details

This is basically the inverse of estimating the poverty rate (headcount
or population share) below the poverty line. In this case, you provide
the headcount and `pipgs_quantile` returns the "poverty line".

The quantiles are calculated as function of the mean of the distribution
times an `x` factor. Basically, the quantile is `x` times the mean. By
default, the mean is equal to 1, which implies that, if no mean value if
provided, the return value is equal to `x`.

**NOTE:** the outcome from `pipgd_quantile` is not necessarily the
inverse of
[pipgd_pov_headcount](https://pip-technical-team.github.io/pipster/reference/pipgd_pov_headcount.md).
The reason for this ia that,
[pipgd_pov_headcount](https://pip-technical-team.github.io/pipster/reference/pipgd_pov_headcount.md)
selects the Lorenz parametrization that fits better that the specified
point of the distribution (e.i., the poverty lines). pipgd_quantile, in
contrast, use the same Lorenz parametrization for any point. The lorenz
used is the one that fits best for all distributional measures.

## Examples

``` r
pipgd_quantile(welfare = pip_gd$L,
               weight  = pip_gd$P)
#> Error in wbpip:::check_curve_validity_lq(params$gd_params$lq$reg_results$coef[["A"]],     params$gd_params$lq$reg_results$coef[["B"]], params$gd_params$lq$reg_results$coef[["C"]],     params$gd_params$lq$key_values$e, params$gd_params$lq$key_values$m,     params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2): unused arguments (params$gd_params$lq$key_values$m, params$gd_params$lq$key_values$n, params$gd_params$lq$key_values$r^2)
```
