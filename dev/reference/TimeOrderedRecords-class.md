# A class for the identifiers of DateTime and ID records in spatial data.

The main use of this class and creator function is for
[`SpatialPointsDataFrame-class`](https://edzer.github.io/sp/reference/SpatialPointsDataFrame-class.html)s
which are used with TimeOrderedRecords for the class `trip`.

## Value

S4 object, TimeOrderedRecords (a class to hold the names of the
date-time and id columns)

## Note

Future versions may change significantly, this class is very basic and
could probably be implemented in a better way. Specifying TOR columns by
formula would be a useful addition.

## Slots

- `TOR.columns`::

  2-element vector of class `"character"`

## See also

[`TimeOrderedRecords`](https://trackage.github.io/trip/dev/reference/TimeOrderedRecords.md),
[`trip`](https://trackage.github.io/trip/dev/reference/trip-methods.md)
for creating trip objects, and
[`trip-class`](https://trackage.github.io/trip/dev/reference/trip-class.md)
for that class

## Examples

``` r
showClass("TimeOrderedRecords")
#> Class "TimeOrderedRecords" [package "trip"]
#> 
#> Slots:
#>                   
#> Name:  TOR.columns
#> Class:   character
#> 
#> Known Subclasses: "trip"
tor <- new("TimeOrderedRecords", TOR.columns=c("datetime", "ID"))
```
