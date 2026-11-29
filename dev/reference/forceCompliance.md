# Function to ensure dates and times are in order with trip ID

A convenience function, that removes duplicate rows, sorts by the
date-times within ID, and removes duplicates from a data frame or
SpatialPointsDataFrame.

## Usage

``` r
forceCompliance(x, tor)
```

## Arguments

- x:

  [`data.frame`](https://rdrr.io/r/base/data.frame.html) or
  [`SpatialPointsDataFrame-class`](https://edzer.github.io/sp/reference/SpatialPointsDataFrame-class.html)

- tor:

  character vector of names of date-times and trip ID columns

## Value

[`data.frame`](https://rdrr.io/r/base/data.frame.html) or
[`SpatialPointsDataFrame-class`](https://edzer.github.io/sp/reference/SpatialPointsDataFrame-class.html).

## Note

It's really important that data used are of a given quality, but this
function makes the most common trip problems easy to apply.

## See also

[`trip`](https://trackage.github.io/trip/dev/reference/trip-methods.md)
