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

[`trip`](https://trackage.github.io/trip/dev/reference/trip-methods.md)
for examples of directly using the class.

[`trip-accessors`](https://trackage.github.io/trip/dev/reference/trip-accessors.md)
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
#> 1             1          5 2026-11-29 18:29:17 2026-11-29 18:29:21       4 secs
#> 2             2          5 2026-11-29 18:29:22 2026-11-29 18:29:26       4 secs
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
#>  Min.   :2026-11-29 18:29:17   1:5  
#>  1st Qu.:2026-11-29 18:29:19   2:5  
#>  Median :2026-11-29 18:29:21        
#>  Mean   :2026-11-29 18:29:21        
#>  3rd Qu.:2026-11-29 18:29:23        
#>  Max.   :2026-11-29 18:29:26        
#> 
plot(tr)
lines(tr)


dim(tr)
#> [1] 10  2
names(tr)
#> [1] "tms" "id" 
subset(tr, id == "2")
#>         coordinates                        tms id
#> 6    (6, 0.2138324) 2026-11-29 18:29:22.026959  2
#> 7   (7, -0.6243647) 2026-11-29 18:29:23.026959  2
#> 8    (8, 0.4857591) 2026-11-29 18:29:24.026959  2
#> 9      (9, 1.33736) 2026-11-29 18:29:25.026959  2
#> 10 (10, -0.5090369) 2026-11-29 18:29:26.026959  2
as.data.frame(tr)
#>     x           y                 tms id
#> 1   1 -1.95503617 2026-11-29 18:29:17  1
#> 2   2  1.83991921 2026-11-29 18:29:18  1
#> 3   3  0.85250770 2026-11-29 18:29:19  1
#> 4   4  0.02695637 2026-11-29 18:29:20  1
#> 5   5 -0.82237577 2026-11-29 18:29:21  1
#> 6   6  0.21383237 2026-11-29 18:29:22  2
#> 7   7 -0.62436467 2026-11-29 18:29:23  2
#> 8   8  0.48575912 2026-11-29 18:29:24  2
#> 9   9  1.33736021 2026-11-29 18:29:25  2
#> 10 10 -0.50903695 2026-11-29 18:29:26  2

tr[1:3, ]
#>      coordinates                        tms id
#> 1 (1, -1.955036) 2026-11-29 18:29:17.026959  1
#> 2  (2, 1.839919) 2026-11-29 18:29:18.026959  1
#> 3 (3, 0.8525077) 2026-11-29 18:29:19.026959  1
tr[, 1]
#> trip-defining Date or ID columns dropped, reverting to SpatialPointsDataFrame
#> 
#>         coordinates                        tms
#> 1    (1, -1.955036) 2026-11-29 18:29:17.026959
#> 2     (2, 1.839919) 2026-11-29 18:29:18.026959
#> 3    (3, 0.8525077) 2026-11-29 18:29:19.026959
#> 4   (4, 0.02695637) 2026-11-29 18:29:20.026959
#> 5   (5, -0.8223758) 2026-11-29 18:29:21.026959
#> 6    (6, 0.2138324) 2026-11-29 18:29:22.026959
#> 7   (7, -0.6243647) 2026-11-29 18:29:23.026959
#> 8    (8, 0.4857591) 2026-11-29 18:29:24.026959
#> 9      (9, 1.33736) 2026-11-29 18:29:25.026959
#> 10 (10, -0.5090369) 2026-11-29 18:29:26.026959
tr[[1]]
#>  [1] "2026-11-29 18:29:17 UTC" "2026-11-29 18:29:18 UTC"
#>  [3] "2026-11-29 18:29:19 UTC" "2026-11-29 18:29:20 UTC"
#>  [5] "2026-11-29 18:29:21 UTC" "2026-11-29 18:29:22 UTC"
#>  [7] "2026-11-29 18:29:23 UTC" "2026-11-29 18:29:24 UTC"
#>  [9] "2026-11-29 18:29:25 UTC" "2026-11-29 18:29:26 UTC"


```
