# Functions to retrieve DateTime and ID data from within (Spatial) data frames.

Functions for retrieving the names of the columns used for DateTime and
ID, as well as the data.

## Usage

``` r
getTORnames(obj)

getTimeID(obj)

# S3 method for class 'summary.TORdata'
print(x, ...)
```

## Arguments

- obj:

  `trip` object.

- x:

  trip object

- ...:

  currently ignored

## Value

`getTORnames` retrieves the column names from an object extending the
class `TimeOrderedRecords`, and `getTimeID` returns the data as a data
frame from an object extending the class `TimeOrderedRecords`.

## See also

[`trip-class`](https://trackage.github.io/trip/dev/reference/trip-class.md),
for the use of this class with
[`SpatialPointsDataFrame-class`](https://edzer.github.io/sp/reference/SpatialPointsDataFrame-class.html).

[`trip`](https://trackage.github.io/trip/dev/reference/trip-methods.md)

## Examples

``` r


tor <- TimeOrderedRecords(c("time", "id"))
getTORnames(tor)
#> [1] "time" "id"  
```
