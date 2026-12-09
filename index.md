# Estimate indicators from grouped data

pipster · Estimation

Use higher-level R functions for grouped-data poverty and distribution
estimates built on wbpip methodology.

[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/pipster/reference/index.md)

## Start here

Grouped distributions can be expressed as cumulative population and
welfare shares. Use two increasing vectors that end at one to inspect
the input type, then choose the estimator you need.

``` r

population <- seq(0.1, 1, by = 0.1)
welfare <- population^2
pipster::identify_pip_type(welfare = welfare, weight = population)
pipster::pipgd_pov_headcount(welfare = welfare, weight = population,
                            mean = 10, povline = 3)
```

## Guides and reference

### [Identify an input](https://pip-technical-team.github.io/pipster/reference/identify_pip_type.md)

Recognize the distribution format.

### [Poverty gap](https://pip-technical-team.github.io/pipster/reference/pipgd_pov_gap.md)

Estimate the depth of poverty at a specified line.

### [Quantiles](https://pip-technical-team.github.io/pipster/reference/pipgd_quantile.md)

Locate quantiles in the fitted distribution.

### [Statistical methods](https://pip-technical-team.github.io/wbpip/)

Read the underlying wbpip methods.

## Installation

For a coordinated installation, use the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
