# check if elements of vector sum up to 1 or (100)

This functions uses a heuristic to round up the sum to the closest
integers, as it is possible to have vectors that are intended to sum up
to 1, but for they fail because of precision.

## Usage

``` r
sum_up_to_one(x, digits = 0)
```

## Arguments

- x:

  numeric: vector whose elements might sum up to 1 or 100

- digits:

  numeric: threshold of the sum. Default is 0 decimals

## Value

logical
