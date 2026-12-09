<div class="pip-hero"><p class="pip-kicker">pipster · Estimation</p><h1>Estimate indicators from grouped data</h1><p class="pip-intro">Use higher-level R functions for grouped-data poverty and distribution estimates built on wbpip methodology.</p><div class="pip-actions"><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

## Start here

Grouped distributions can be expressed as cumulative population and welfare shares. Use two increasing vectors that end at one to inspect the input type, then choose the estimator you need.

```r
population <- seq(0.1, 1, by = 0.1)
welfare <- population^2
pipster::identify_pip_type(welfare = welfare, weight = population)
pipster::pipgd_pov_headcount(welfare = welfare, weight = population,
                            mean = 10, povline = 3)
```

## Guides and reference

<div class="pip-directory">
<div class="pip-card"><h3><a href="reference/identify_pip_type.html">Identify an input</a></h3><p>Recognize the distribution format.</p></div>
<div class="pip-card"><h3><a href="reference/pipgd_pov_gap.html">Poverty gap</a></h3><p>Estimate the depth of poverty at a specified line.</p></div>
<div class="pip-card"><h3><a href="reference/pipgd_quantile.html">Quantiles</a></h3><p>Locate quantiles in the fitted distribution.</p></div>
<div class="pip-card"><h3><a href="https://pip-technical-team.github.io/wbpip/">Statistical methods</a></h3><p>Read the underlying wbpip methods.</p></div>
</div>

## Installation

For a coordinated installation, use the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
