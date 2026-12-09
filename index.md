# Estimate indicators from grouped data

pipster · Estimation

Use higher-level R functions for grouped-data poverty and distribution
estimates built on wbpip methodology.

[Install](#installation)[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/pipster/reference/index.md)

Use pipster when your input is a set of cumulative population and
welfare shares. Fit the grouped distribution, then use it to estimate a
poverty headcount, gap or quantile. The example below uses the same
bundled data as the function reference.

## Installation

Install wbpip alongside pipster for the estimation methods.

``` r

if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak(c(
  "PIP-Technical-Team/pipster@PROD",
  "PIP-Technical-Team/wbpip@PROD"
), dependencies = NA)
library(pipster)
```

For coordinated setup and pinned versions, see the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

## Start here

Grouped distributions can be expressed as cumulative population and
welfare shares. Use two increasing vectors that end at one to inspect
the input type, then choose the estimator you need.

``` r

grouped <- pipster::pip_gd
pipster::pipgd_pov_headcount(
  welfare = grouped$L, weight = grouped$P,
  mean = 109.90, povline = 89, complete = FALSE
)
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

## Where it fits

pipster offers focused R interfaces for grouped-data estimation using
methods in wbpip. It occupies the estimation stage alongside wbpip.

**From inputs to indicators** · Prepare data → Estimate indicators →
Serve results

### Prepare

- [pipaux](https://pip-technical-team.github.io/pipaux/)
- [pipdata](https://pip-technical-team.github.io/pipdata/)
- [pipload](https://pip-technical-team.github.io/pipload/)

### Estimate

- [wbpip](https://pip-technical-team.github.io/wbpip/)
- [pipster](https://pip-technical-team.github.io/pipster/)

### Serve

- [pipapi](https://pip-technical-team.github.io/pipapi/)

### Set up and coordinate

- [metapip](https://pip-technical-team.github.io/metapip/)
- [pipfun](https://pip-technical-team.github.io/pipfun/)
- [pipsystem](https://pip-technical-team.github.io/pipsystem/)

### Test separately

- [pipfaker (in
  progress)](https://pip-technical-team.github.io/pipfaker/)
