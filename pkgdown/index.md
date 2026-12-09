<div class="pip-hero"><p class="pip-kicker">pipster · Estimation</p><h1>Estimate indicators from grouped data</h1><p class="pip-intro">Use higher-level R functions for grouped-data poverty and distribution estimates built on wbpip methodology.</p><div class="pip-actions"><a href="#installation">Install</a><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

Use pipster when your input is a set of cumulative population and welfare shares. Fit the grouped distribution, then use it to estimate a poverty headcount, gap or quantile. The example below uses the same bundled data as the function reference.

## Installation

Install wbpip alongside pipster for the estimation methods.

```r
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak(c(
  "PIP-Technical-Team/pipster@PROD",
  "PIP-Technical-Team/wbpip@PROD"
), dependencies = NA)
library(pipster)
```

For coordinated setup and pinned versions, see the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

## Start here

Grouped distributions can be expressed as cumulative population and welfare shares. Use two increasing vectors that end at one to inspect the input type, then choose the estimator you need.

```r
grouped <- pipster::pip_gd
pipster::pipgd_pov_headcount(
  welfare = grouped$L, weight = grouped$P,
  mean = 109.90, povline = 89, complete = FALSE
)
```

## Guides and reference

<div class="pip-directory">
<div class="pip-card"><h3><a href="reference/identify_pip_type.html">Identify an input</a></h3><p>Recognize the distribution format.</p></div>
<div class="pip-card"><h3><a href="reference/pipgd_pov_gap.html">Poverty gap</a></h3><p>Estimate the depth of poverty at a specified line.</p></div>
<div class="pip-card"><h3><a href="reference/pipgd_quantile.html">Quantiles</a></h3><p>Locate quantiles in the fitted distribution.</p></div>
<div class="pip-card"><h3><a href="https://pip-technical-team.github.io/wbpip/">Statistical methods</a></h3><p>Read the underlying wbpip methods.</p></div>
</div>

## Where it fits

pipster offers focused R interfaces for grouped-data estimation using methods in wbpip. It occupies the estimation stage alongside wbpip.

<nav class="pip-map" aria-label="PIP ecosystem map">
<p class="pip-map-flow"><strong>From inputs to indicators</strong> · Prepare data → Estimate indicators → Serve results</p>
<div class="pip-stages">
<section><h3>Prepare</h3><ul><li><a href="https://pip-technical-team.github.io/pipaux/">pipaux</a></li><li><a href="https://pip-technical-team.github.io/pipdata/">pipdata</a></li><li><a href="https://pip-technical-team.github.io/pipload/">pipload</a></li></ul></section>
<section><h3>Estimate</h3><ul><li><a href="https://pip-technical-team.github.io/wbpip/">wbpip</a></li><li><a href="https://pip-technical-team.github.io/pipster/" aria-current="page">pipster</a></li></ul></section>
<section><h3>Serve</h3><ul><li><a href="https://pip-technical-team.github.io/pipapi/">pipapi</a></li></ul></section>
<section><h3>Set up and coordinate</h3><ul><li><a href="https://pip-technical-team.github.io/metapip/">metapip</a></li><li><a href="https://pip-technical-team.github.io/pipfun/">pipfun</a></li><li><a href="https://pip-technical-team.github.io/pipsystem/">pipsystem</a></li></ul></section>
<section><h3>Test separately</h3><ul><li><a href="https://pip-technical-team.github.io/pipfaker/">pipfaker (in progress)</a></li></ul></section>
</div>
</nav>
