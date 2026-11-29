# Split trip events into exact time-based boundaries.

Split trip events within a single object into exact time boundaries,
adding interpolated coordinates as required.

## Usage

``` r
# S3 method for class 'trip'
cut(x, breaks, ...)
```

## Arguments

- x:

  A trip object.

- breaks:

  A character string such as the `breaks` argument for
  [`cut.POSIXt`](https://rdrr.io/r/base/cut.POSIXt.html), or
  alternatively a vector of date-time boundaries. (If the latter these
  must encompass all the time range of the entire trip object.)

- ...:

  Unused arguments.

## Value

list of S4 trip objects, each with aligned boundaries in time based on
cutting the input into intervals

A list of trip objects, named by the time boundary in which they lie.

## Details

Motion between boundaries is assumed linear and extra coordinates are
added at the cut points.

This function was completely rewritten in version 1.1-20.

## See also

See also
[`tripGrid`](https://trackage.github.io/trip/dev/reference/tripGrid.md).

## Author

Michael D. Sumner and Sebastian Luque

## Examples

``` r

# \donttest{
set.seed(66)
d <- data.frame(x=1:100, y=rnorm(100, 1, 10),
                tms= as.POSIXct(as.character(Sys.time()), tz = "GMT") + c(seq(10, 1000, length=50),
                seq(100, 1500, length=50)), id=gl(2, 50))
sp::coordinates(d) <- ~x+y
tr <- trip(d, c("tms", "id"))
#> Warning: input looks like longitude/latitude data, assuming +proj=longlat +datum=WGS84

cut(tr, "200 sec")
#> [[1]]
#> 
#> Object of class trip
#>   tripID ("id") No.Records  startTime ("time")    endTime ("time")
#> 1             1         22 2026-11-29 18:29:15 2026-11-29 18:35:55
#> 2             2          5 2026-11-29 18:30:45 2026-11-29 18:32:35
#>    tripDuration
#> 1 6.666667 mins
#> 2 1.833333 mins
#> 
#>   data.columns data.class                  
#> 1         time    POSIXct **trip DateTime**
#> 2           id     factor **trip ID**      
#> 
#> 
#> [[2]]
#> 
#> Object of class trip
#>   tripID ("id") No.Records  startTime ("time")    endTime ("time")
#> 1             1         12 2026-11-29 18:35:55 2026-11-29 18:39:15
#> 2             2          9 2026-11-29 18:32:35 2026-11-29 18:35:55
#>    tripDuration
#> 1 3.333333 mins
#> 2 3.333333 mins
#> 
#>   data.columns data.class                  
#> 1         time    POSIXct **trip DateTime**
#> 2           id     factor **trip ID**      
#> 
#> 
#> [[3]]
#> 
#> Object of class trip
#>   tripID ("id") No.Records  startTime ("time")    endTime ("time")
#> 1             1         12 2026-11-29 18:39:15 2026-11-29 18:42:35
#> 2             2          9 2026-11-29 18:35:55 2026-11-29 18:39:15
#>    tripDuration
#> 1 3.333333 mins
#> 2 3.333333 mins
#> 
#>   data.columns data.class                  
#> 1         time    POSIXct **trip DateTime**
#> 2           id     factor **trip ID**      
#> 
#> 
#> [[4]]
#> 
#> Object of class trip
#>   tripID ("id") No.Records  startTime ("time")    endTime ("time")
#> 1             1         12 2026-11-29 18:42:35 2026-11-29 18:45:55
#> 2             2          9 2026-11-29 18:39:15 2026-11-29 18:42:35
#>    tripDuration
#> 1 3.333333 mins
#> 2 3.333333 mins
#> 
#>   data.columns data.class                  
#> 1         time    POSIXct **trip DateTime**
#> 2           id     factor **trip ID**      
#> 
#> 
#> [[5]]
#> 
#> Object of class trip
#>   tripID ("id") No.Records  startTime ("time")    endTime ("time")
#> 1             2          9 2026-11-29 18:42:35 2026-11-29 18:45:55
#>    tripDuration
#> 1 3.333333 mins
#> 
#>   data.columns data.class                  
#> 1         time    POSIXct **trip DateTime**
#> 2           id     factor **trip ID**      
#> 
#> 
#> [[6]]
#> 
#> Object of class trip
#>   tripID ("id") No.Records  startTime ("time")    endTime ("time")
#> 1             2          9 2026-11-29 18:45:55 2026-11-29 18:49:15
#>    tripDuration
#> 1 3.333333 mins
#> 
#>   data.columns data.class                  
#> 1         time    POSIXct **trip DateTime**
#> 2           id     factor **trip ID**      
#> 
#> 
#> [[7]]
#> 
#> Object of class trip
#>   tripID ("id") No.Records  startTime ("time")    endTime ("time")
#> 1             2          9 2026-11-29 18:49:15 2026-11-29 18:52:35
#>    tripDuration
#> 1 3.333333 mins
#> 
#>   data.columns data.class                  
#> 1         time    POSIXct **trip DateTime**
#> 2           id     factor **trip ID**      
#> 
#> 

bound.dates <- seq(min(tr$tms) - 1, max(tr$tms) + 1, length=5)
trip.list <- cut(tr, bound.dates)
bb <- sp::bbox(tr)
cn <- c(20, 8)
g <- sp::GridTopology(bb[, 1], apply(bb, 1, diff) / (cn - 1), cn)

tg <- tripGrid(tr, grid=g)
tg <- sp::as.image.SpatialGridDataFrame(tg)
tg$x <- tg$x - diff(tg$x[1:2]) / 2
tg$y <- tg$y - diff(tg$y[1:2]) / 2

op <- par(mfcol=c(4, 1), mar=c(2, 2, 2, 1))
for (i in 1:length(trip.list)) {
  plot(sp::coordinates(tr), pch=16, cex=0.7)
  title(names(trip.list)[i], cex.main=0.9)
  lines(trip.list[[i]])
  abline(h=tg$y, v=tg$x, col="grey")
  image(tripGrid(trip.list[[i]], grid=g), interpolate=FALSE,
  col=c("white", grey(seq(0.2, 0.7,  length=256))),add=TRUE)
  abline(h=tg$y, v=tg$x,  col="grey")
  lines(trip.list[[i]])
  points(trip.list[[i]], pch=16, cex=0.7)
}


par(op)
print("you may need to resize the window to see the grid data")
#> [1] "you may need to resize the window to see the grid data"

cn <- c(200, 80)
g <- sp::GridTopology(bb[, 1], apply(bb, 1, diff) / (cn - 1), cn)

tg <- tripGrid(tr, grid=g)
tg <- sp::as.image.SpatialGridDataFrame(tg)
tg$x <- tg$x - diff(tg$x[1:2]) / 2
tg$y <- tg$y - diff(tg$y[1:2]) / 2

op <- par(mfcol=c(4, 1), mar=c(2, 2, 2, 1))
for (i in 1:length(trip.list)) {
  plot(sp::coordinates(tr), pch=16, cex=0.7)
  title(names(trip.list)[i], cex.main=0.9)
  image(tripGrid(trip.list[[i]], grid=g, method="density", sigma=1),
        interpolate=FALSE,
        col=c("white", grey(seq(0.2, 0.7, length=256))),
        add=TRUE)
  lines(trip.list[[i]])
  points(trip.list[[i]], pch=16, cex=0.7)
}


par(op)
print("you may need to resize the window to see the grid data")
#> [1] "you may need to resize the window to see the grid data"

# }

data("walrus818", package = "trip")
if (requireNamespace("lubridate", quietly = TRUE)) {
walrus_list <- cut(walrus818, seq(lubridate::floor_date(min(walrus818$DataDT), "month"),
lubridate::ceiling_date(max(walrus818$DataDT), "month"), by = "1 month"))
g <- rasterize(walrus818) * NA_real_
stk <- raster::stack(lapply(walrus_list, rasterize, grid = g))
st <- raster::aggregate(stk, fact = 4, fun = sum, na.rm = TRUE)
st[!st > 0] <- NA_real_

plot(st, col = oc.colors(52))
}
```
