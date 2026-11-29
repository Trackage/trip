# A class for sets of animal trips (track data).

An extension of
[`SpatialPointsDataFrame-class`](https://edzer.github.io/sp/reference/SpatialPointsDataFrame-class.html)
by including `"TimeOrderedRecords"`. The records within the data frame
are explicitly ordered by DateTime data within IDs.

## Objects from the Class

Objects can be created by calls of the form
`trip(obj="SpatialPointsDataFrame", TORnames="TimeOrderedRecords")`. The
object contains all the slots present within a
[`SpatialPointsDataFrame-class`](https://edzer.github.io/sp/reference/SpatialPointsDataFrame-class.html),
particularly `data` which contains columns of at least those specified
by `TOR.columns`.

## See also

[`trip`](https://trackage.github.io/trip/reference/trip-methods.md) for
examples of directly using the class.

[`trip-accessors`](https://trackage.github.io/trip/reference/trip-accessors.md)
describes methods for accessing information on `trip` objects.

## Examples

``` r


showClass("trip")
#> Class "trip" [package "trip"]
#> 
#> Slots:
#>                                                                               
#> Name:  TOR.columns        data  coords.nrs      coords        bbox proj4string
#> Class:   character  data.frame     numeric      matrix      matrix         CRS
#> 
#> Extends: 
#> Class "TimeOrderedRecords", directly
#> Class "SpatialPointsDataFrame", directly
#> Class "SpatialPoints", by class "SpatialPointsDataFrame", distance 2
#> Class "Spatial", by class "SpatialPointsDataFrame", distance 3
#> Class "SpatialVector", by class "SpatialPointsDataFrame", distance 3

d <- data.frame(x=1:10, y=rnorm(10), tms=Sys.time() + 1:10, id=gl(2, 5))
tr <- trip(d)
#> Warning: input looks like longitude/latitude data, assuming +proj=longlat +datum=WGS84

summary(tr)
#> 
#> Object of class trip
#>   tripID ("id") No.Records   startTime ("tms")     endTime ("tms") tripDuration
#> 1             1          5 2026-11-29 08:59:16 2026-11-29 08:59:20       4 secs
#> 2             2          5 2026-11-29 08:59:21 2026-11-29 08:59:25       4 secs
#>   tripDistance meanSpeed  maxSpeed
#> 1     879.6374  791673.6 1562887.2
#> 2     688.8906  620001.5  837132.6
#> 
#> Total trip duration: 8 seconds (0 hours, 8 seconds)
#> 
#> Derived from Spatial data:
#> 
#> Object of class SpatialPointsDataFrame
#> Coordinates:
#>         min       max
#> x  1.000000 10.000000
#> y -1.955036  1.839919
#> Is projected: FALSE 
#> proj4string : [+proj=longlat +datum=WGS84]
#> Number of points: 10
#> Data attributes:
#>       tms                      id   
#>  Min.   :2026-11-29 08:59:16   1:5  
#>  1st Qu.:2026-11-29 08:59:19   2:5  
#>  Median :2026-11-29 08:59:21        
#>  Mean   :2026-11-29 08:59:21        
#>  3rd Qu.:2026-11-29 08:59:23        
#>  Max.   :2026-11-29 08:59:25        
#> 
plot(tr)
lines(tr)


dim(tr)
#> [1] 10  2
names(tr)
#> [1] "tms" "id" 
subset(tr, id == "2")
#>         coordinates                        tms id
#> 6    (6, 0.2138324) 2026-11-29 08:59:21.812099  2
#> 7   (7, -0.6243647) 2026-11-29 08:59:22.812099  2
#> 8    (8, 0.4857591) 2026-11-29 08:59:23.812099  2
#> 9      (9, 1.33736) 2026-11-29 08:59:24.812099  2
#> 10 (10, -0.5090369) 2026-11-29 08:59:25.812099  2
as.data.frame(tr)
#>     x           y                 tms id
#> 1   1 -1.95503617 2026-11-29 08:59:16  1
#> 2   2  1.83991921 2026-11-29 08:59:17  1
#> 3   3  0.85250770 2026-11-29 08:59:18  1
#> 4   4  0.02695637 2026-11-29 08:59:19  1
#> 5   5 -0.82237577 2026-11-29 08:59:20  1
#> 6   6  0.21383237 2026-11-29 08:59:21  2
#> 7   7 -0.62436467 2026-11-29 08:59:22  2
#> 8   8  0.48575912 2026-11-29 08:59:23  2
#> 9   9  1.33736021 2026-11-29 08:59:24  2
#> 10 10 -0.50903695 2026-11-29 08:59:25  2

tr[1:3, ]
#>      coordinates                        tms id
#> 1 (1, -1.955036) 2026-11-29 08:59:16.812099  1
#> 2  (2, 1.839919) 2026-11-29 08:59:17.812099  1
#> 3 (3, 0.8525077) 2026-11-29 08:59:18.812099  1
tr[, 1]
#> trip-defining Date or ID columns dropped, reverting to SpatialPointsDataFrame
#> 
#>         coordinates                        tms
#> 1    (1, -1.955036) 2026-11-29 08:59:16.812099
#> 2     (2, 1.839919) 2026-11-29 08:59:17.812099
#> 3    (3, 0.8525077) 2026-11-29 08:59:18.812099
#> 4   (4, 0.02695637) 2026-11-29 08:59:19.812099
#> 5   (5, -0.8223758) 2026-11-29 08:59:20.812099
#> 6    (6, 0.2138324) 2026-11-29 08:59:21.812099
#> 7   (7, -0.6243647) 2026-11-29 08:59:22.812099
#> 8    (8, 0.4857591) 2026-11-29 08:59:23.812099
#> 9      (9, 1.33736) 2026-11-29 08:59:24.812099
#> 10 (10, -0.5090369) 2026-11-29 08:59:25.812099
tr[[1]]
#>  [1] "2026-11-29 08:59:16 UTC" "2026-11-29 08:59:17 UTC"
#>  [3] "2026-11-29 08:59:18 UTC" "2026-11-29 08:59:19 UTC"
#>  [5] "2026-11-29 08:59:20 UTC" "2026-11-29 08:59:21 UTC"
#>  [7] "2026-11-29 08:59:22 UTC" "2026-11-29 08:59:23 UTC"
#>  [9] "2026-11-29 08:59:24 UTC" "2026-11-29 08:59:25 UTC"


```
