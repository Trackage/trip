# Package index

## Trip objects

Create and access trip objects.

- [`trip-package`](https://trackage.github.io/trip/dev/reference/trip-package.md)
  : trip.

- [`trip-class`](https://trackage.github.io/trip/dev/reference/trip-class.md)
  [`lines,trip-method`](https://trackage.github.io/trip/dev/reference/trip-class.md)
  [`plot,trip,missing-method`](https://trackage.github.io/trip/dev/reference/trip-class.md)
  [`show,trip-method`](https://trackage.github.io/trip/dev/reference/trip-class.md)
  [`show,summary.TORdata-method`](https://trackage.github.io/trip/dev/reference/trip-class.md)
  [`summary,trip-method`](https://trackage.github.io/trip/dev/reference/trip-class.md)
  [`subset,trip-method`](https://trackage.github.io/trip/dev/reference/trip-class.md)
  : A class for sets of animal trips (track data).

- [`trip()`](https://trackage.github.io/trip/dev/reference/trip-methods.md)
  [`` `trip<-`() ``](https://trackage.github.io/trip/dev/reference/trip-methods.md)
  [`split(`*`<trip>`*`,`*`<ANY>`*`)`](https://trackage.github.io/trip/dev/reference/trip-methods.md)
  [`` `[`( ``*`<trip>`*`,`*`<ANY>`*`,`*`<ANY>`*`,`*`<ANY>`*`)`](https://trackage.github.io/trip/dev/reference/trip-methods.md)
  :

  Function to handle animal track data, organized as `trip` objects

- [`TimeOrderedRecords-class`](https://trackage.github.io/trip/dev/reference/TimeOrderedRecords-class.md)
  : A class for the identifiers of DateTime and ID records in spatial
  data.

- [`TimeOrderedRecords()`](https://trackage.github.io/trip/dev/reference/TimeOrderedRecords.md)
  : TimeOrderedRecords

- [`getTORnames()`](https://trackage.github.io/trip/dev/reference/trip-accessors.md)
  [`getTimeID()`](https://trackage.github.io/trip/dev/reference/trip-accessors.md)
  [`print(`*`<summary.TORdata>`*`)`](https://trackage.github.io/trip/dev/reference/trip-accessors.md)
  : Functions to retrieve DateTime and ID data from within (Spatial)
  data frames.

## Coercion

Convert to and from other track and spatial classes.

- [`as.trip()`](https://trackage.github.io/trip/dev/reference/as.trip-methods.md)
  [`ltraj2trip()`](https://trackage.github.io/trip/dev/reference/as.trip-methods.md)
  :

  Coercion from other classes to `trip` objects

- [`as.ppp(`*`<trip>`*`)`](https://trackage.github.io/trip/dev/reference/as.Other.md)
  [`as.psp(`*`<trip>`*`)`](https://trackage.github.io/trip/dev/reference/as.Other.md)
  [`as.track_xyt.trip()`](https://trackage.github.io/trip/dev/reference/as.Other.md)
  [`explode()`](https://trackage.github.io/trip/dev/reference/as.Other.md)
  : As ("trip", other-classes)

- [`reproj(`*`<trip>`*`)`](https://trackage.github.io/trip/dev/reference/reproj.md)
  : Reprojection

## Reading and writing

- [`readArgos()`](https://trackage.github.io/trip/dev/reference/readArgos.md)
  [`readDiag()`](https://trackage.github.io/trip/dev/reference/readArgos.md)
  : Read Argos "DAT" or "DIAG" files
- [`write_track_kml()`](https://trackage.github.io/trip/dev/reference/write_track_kml.md)
  : Create a time-continuous KML file

## Cleaning and filtering

Order, repair and filter tracks.

- [`forceCompliance()`](https://trackage.github.io/trip/dev/reference/forceCompliance.md)
  : Function to ensure dates and times are in order with trip ID
- [`adjust.duplicateTimes()`](https://trackage.github.io/trip/dev/reference/adjust.duplicateTimes.md)
  : Adjust duplicate DateTime values
- [`sepIdGaps()`](https://trackage.github.io/trip/dev/reference/sepIdGaps.md)
  : Separate a set of IDs based on gaps
- [`speedfilter()`](https://trackage.github.io/trip/dev/reference/speedfilter.md)
  : Filter track data for speed
- [`sda()`](https://trackage.github.io/trip/dev/reference/sda.md) :
  Filter track for speed, distance and angle.
- [`argos.sigma()`](https://trackage.github.io/trip/dev/reference/argos.sigma.md)
  : Assign numeric values for Argos "class"

## Track metrics

- [`trackAngle()`](https://trackage.github.io/trip/dev/reference/trackAngle.md)
  : Determine internal angles along a track
- [`trackDistance()`](https://trackage.github.io/trip/dev/reference/trackDistance.md)
  : Determine distances along a track
- [`homedist()`](https://trackage.github.io/trip/dev/reference/homedist.md)
  : Calculate maximum distance from 'home' for each trip
- [`interp_equal()`](https://trackage.github.io/trip/dev/reference/interp_equal.md)
  : Track intermediate points

## Time spent gridding

Summarise time spent on a grid.

- [`tripGrid()`](https://trackage.github.io/trip/dev/reference/tripGrid.md)
  : Generate a grid of time spent by line-to-cell gridding
- [`tripGrid.interp()`](https://trackage.github.io/trip/dev/reference/tripGrid.interp.md)
  [`kdePoints()`](https://trackage.github.io/trip/dev/reference/tripGrid.interp.md)
  [`countPoints()`](https://trackage.github.io/trip/dev/reference/tripGrid.interp.md)
  : Generate a grid of time spent using approximate methods
- [`rasterize(`*`<trip>`*`,`*`<missing>`*`)`](https://trackage.github.io/trip/dev/reference/rasterize.md)
  [`rasterize(`*`<trip>`*`,`*`<RasterLayer>`*`)`](https://trackage.github.io/trip/dev/reference/rasterize.md)
  : Rasterize trip objects based on line-segment attributes.
- [`makeGridTopology()`](https://trackage.github.io/trip/dev/reference/makeGridTopology.md)
  : Generate a GridTopology from a Spatial object
- [`cut(`*`<trip>`*`)`](https://trackage.github.io/trip/dev/reference/cut.trip.md)
  : Split trip events into exact time-based boundaries.

## Colours and data

- [`oc.theme()`](https://trackage.github.io/trip/dev/reference/oc.theme.md)
  [`oc.colors()`](https://trackage.github.io/trip/dev/reference/oc.theme.md)
  : SeaWiFS ocean colour colours
- [`walrus818`](https://trackage.github.io/trip/dev/reference/walrus818.md)
  : Walrus tracking data set.
- [`world_north`](https://trackage.github.io/trip/dev/reference/world_north.md)
  : World north polygons

## Deprecated and internal

- [`as.SpatialLinesDataFrame.trip()`](https://trackage.github.io/trip/dev/reference/trip.split.exact.md)
  [`trip.split.exact()`](https://trackage.github.io/trip/dev/reference/trip.split.exact.md)
  [`as.ltraj.trip()`](https://trackage.github.io/trip/dev/reference/trip.split.exact.md)
  [`as.trip.SpatialLinesDataFrame()`](https://trackage.github.io/trip/dev/reference/trip.split.exact.md)
  : Deprecated functions in trip
- [`.validTORdata()`](https://trackage.github.io/trip/dev/reference/trip-internal.md)
  [`.intpFun()`](https://trackage.github.io/trip/dev/reference/trip-internal.md)
  [`.abdali()`](https://trackage.github.io/trip/dev/reference/trip-internal.md)
  [`.oc.col`](https://trackage.github.io/trip/dev/reference/trip-internal.md)
  [`.distances()`](https://trackage.github.io/trip/dev/reference/trip-internal.md)
  [`.g2ow()`](https://trackage.github.io/trip/dev/reference/trip-internal.md)
  : Internal trip Functions
