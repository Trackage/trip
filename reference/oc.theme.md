# SeaWiFS ocean colour colours

Generate ocean colour colours, using the SeaWiFS scheme

## Usage

``` r
oc.theme(x = 50)

oc.colors(n)
```

## Arguments

- x:

  Number of colours to generate as part of a theme

- n:

  Number of colours to generate

## Value

A set of colours or a theme object.

## Details

This is a high-contrast palette, log-scaled originally for ocean
chlorophyll.

## See also

Similar functions in sp
[`spplot`](https://edzer.github.io/sp/reference/spplot.html),
[`bpy.colors`](https://edzer.github.io/sp/reference/bpy.colors.html)

## Examples

``` r
 oc.colors(10)
#>  [1] "#FFFFFF" "#0360FF" "#3CC0FF" "#22DEA2" "#2ADB00" "#9BFF00" "#FAFF00"
#>  [8] "#FFA400" "#FF3700" "#AA0000"
 if (requireNamespace("lattice", quietly = TRUE)) {
   lattice::trellis.par.set(oc.theme())
 }
 d <- data.frame(x=1:10, y=rnorm(10), tms=Sys.time() + 1:10, id=gl(2, 5))
tr <- trip(d)
#> Warning: input looks like longitude/latitude data, assuming +proj=longlat +datum=WGS84

 tg <- tripGrid(tr)
 plot(tg)
```
