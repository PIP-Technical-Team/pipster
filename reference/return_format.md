# Return data according to format

Return data according to format

## Usage

``` r
return_format(
  ld,
  var,
  povline = NULL,
  complete = FALSE,
  format = c("dt", "list", "atomic")
)
```

## Arguments

- ld:

  list of data

- var:

  character: name of variable to be returned.

- format:

  character: either "dt" for data.table, "list" or "atomic" for a single
  numeric vector, whose names are corresponding selected Lorenz for each
  value. Default is "dt"

## Value

data.table, list, or atomic vector
