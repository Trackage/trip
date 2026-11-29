# Changelog

## trip 1.10.1

CRAN release: 2026-11-29

- Fixed
  [`trackDistance()`](https://trackage.github.io/trip/dev/reference/trackDistance.md)
  for longitude/latitude input given as four vectors (`x1, y1, x2, y2`)
  where the pairs are not consecutive points on a single path. Since
  1.6.0 only the last destination was used, so distances were wrong for
  any other pairing. Distances for a trip or a matrix of coordinates are
  unchanged. Thanks to [@mherzogjr](https://github.com/mherzogjr)
  [\#55](https://github.com/Trackage/trip/issues/55).

- [`speedfilter()`](https://trackage.github.io/trip/dev/reference/speedfilter.md)
  and [`sda()`](https://trackage.github.io/trip/dev/reference/sda.md)
  results may change for longitude/latitude data, as the speeds spanning
  an intervening location were affected by the above. Projected data was
  not affected.

- Remove tests expecting silence.

- Fix situation where all date-times being NA resulted in ‘Error: C
  stack usage 7975700 is too close to the limit’.

- Fixed CRAN notes: tests now use `levels`, `dim` and `dimnames` in
  [`structure()`](https://rdrr.io/r/base/structure.html) rather than the
  deprecated special names, and
  [`rasterize()`](https://trackage.github.io/trip/dev/reference/rasterize.md)
  now has a `\usage` section with all arguments documented.

- Fixed documentation of `as.Other` (undocumented `strict` argument and
  an unmatched `coerce` usage entry).

- Examples using suggested packages (adehabitatLT, lubridate, lattice)
  are now guarded with
  [`requireNamespace()`](https://rdrr.io/r/base/ns-load.html).

- Added missing `\value` documentation for `trip-internal` and
  `trip.split.exact`, updated URLs to https, and updated roxygen2 tags
  (`@aliases`, `"_PACKAGE"`).

## trip 1.9.0

CRAN release: 2023-06-07

- Remove failing test.

## trip 1.8.7

CRAN release: 2022-12-14

- `filter_penSS()` is removed, it didn’t really work reliably and has no
  known users.

- Updated DESCRIPTION, citation, help examples, removed disallowed
  warning suppression, added return value documentation, thanks to CRAN.

- Updated to new spatstat.explore (removed spatstat.core).

## trip 1.8.5

CRAN release: 2021-03-16

- Updated to new spatstat version 2.

- Removed import of maptools.

## trip 1.8.0

CRAN release: 2020-10-28

- Updated and fixed some tests thanks to CRAN.

- New function
  [`interp_equal()`](https://trackage.github.io/trip/dev/reference/interp_equal.md)
  for intermediate points by distance or duration.

- Fixed spurious warnings in tests, thanks to Roger Bivand
  [\#45](https://github.com/Trackage/trip/issues/45).

## trip 1.7.1

CRAN release: 2020-06-15

- Fixed documentation cross-references to sp topic, thanks to CRAN.

- Migrate to reproj to avoid rgdal package. Ancient function
  tripTransform has been removed completely, and spTransform methods are
  now defunct and suggest use of
  [`reproj()`](https://trackage.github.io/trip/dev/reference/reproj.md).

- Removed problematic PROJ strings, thanks to Roger Bivand.

- [`readDiag()`](https://trackage.github.io/trip/dev/reference/readArgos.md)
  and
  [`readArgos()`](https://trackage.github.io/trip/dev/reference/readArgos.md)
  now read all records from a single text vector after reading all raw
  lines. This means they can be used to read data from mixed text
  streams.

- [`readDiag()`](https://trackage.github.io/trip/dev/reference/readArgos.md)
  no longer converts columns id and iq to factor, and gains arguments
  `return_trip` and `read_alt` to control output format.

## trip 1.6.0

CRAN release: 2019-04-15

### MAJOR CHANGES

- BREAKING change: the sp package is now imported rather than full
  Depends. This means that calls to its functions like `coordinates<-`,
  `CRS<-`, `proj4string<-`, `spTransform` will need to be prefixed with
  `sp::`, or with the package explicitly attached with
  [`library(sp)`](https://github.com/edzer/sp/). This may cause some
  pain but should be offset by improvements in helpful ways to create
  trip objects.

- The
  [`trip()`](https://trackage.github.io/trip/dev/reference/trip-methods.md)
  function now accepts raw data frames or grouped data frames, with the
  first four columns assumed to be the x, y, time coordinates and the ID
  column. If the data frame is grouped the first grouping column is used
  as the ID.

- When trip objects are created they are by default forced into basic
  data sense, and so will usually succeed on creation as long as the
  nominated coordinates, trip group ID and date-times are sensible. The
  data will be automatically cleaned up for 1) duplicated records 2)
  duplicated date-times 3) records out of order.

- `summary(trip)` now does not calculate the rolling RMS speed for
  performance reasons, this might be reviewed in future.

- New function `write_track_kml` to produce a compressed Keyhole Markup
  Language (‘KML’) file in ‘KMZ’ form, for use in Google Earth.

### MINOR CHANGES

- `readArgos` gains a new argument `read_alt` which is set to NULL by
  default and maintains existing behaviour. If set to 1 or 2 the
  corresponding “alternative” location is returned. 1 is a standardized
  location corresponding to the original PRV message, and 2 is a “dummy”
  location. Added by request of Chris Ward.

- Now using geodist package rather than internal distance function.
  There’s no speed benefit for moderately small data sets (1000s of
  points) but there is for much larger data. Some small numeric changes
  in distances when using longitude, latitude data - in `trackDistance`
  and `homedist` but at the level of metres in terms of precision.

- New support to coerce to sf with `as(x, "sf")` which creates every
  segment as a LINESTRING. If `sf::st_as_sf()` is used standard coercion
  from sp -\> sf is used and results in POINT.

- Add
  [`trip()`](https://trackage.github.io/trip/dev/reference/trip-methods.md)
  support including coercion from and to the `amt` package type
  `track_xyt`.

- Add
  [`trip()`](https://trackage.github.io/trip/dev/reference/trip-methods.md)
  support for `trackeRdata` objects from the `trackeR` package,
  `mousetrap` objects from the `mousetrap` package. Conversion to these
  types from trip is not practical.

- Add `trip())` support for `sf` objects with POINT geometry. The column
  names for date-time and id must be supplied. Z or M values from XYZ,
  and XYZM, and XYM are currently ignored.

- Add partial
  [`trip()`](https://trackage.github.io/trip/dev/reference/trip-methods.md)
  support for `telemetry` objects from the `ctmm` package, see
  [\#33](https://github.com/Trackage/trip/issues/33).

## trip 1.5.0 and prior

CRAN release: 2016-10-18

- See file
  [ONEWS](https://github.com/Trackage/trip/blob/master/inst/ONEWS).
