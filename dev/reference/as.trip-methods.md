# Coercion from other classes to `trip` objects

Coercing objects to `trip` class

## Usage

``` r
as.trip(x, ...)

ltraj2trip(ltr)
```

## Arguments

- x, ltr:

  ltraj object

- ...:

  Arguments passed to other methods. Ignored for `ltraj` method.

## Value

S4 trip object

## Methods

- coerce:

  `signature(from="ltraj", to="trip")`

- as.trip:

  `signature(x="ltraj")`

## Examples

``` r
 d <- data.frame(x=1:10, y=rnorm(10), tms=Sys.time() + 1:10, id=gl(2, 5))
tr <- trip(d)
#> Warning: input looks like longitude/latitude data, assuming +proj=longlat +datum=WGS84
if (requireNamespace("adehabitatLT", quietly = TRUE)) {
    l <- as(tr, "ltraj")
    ltraj2trip(l)
    as.trip(l)
}
#> Registered S3 methods overwritten by 'adehabitatMA':
#>   method                       from
#>   print.SpatialPixelsDataFrame sp  
#>   print.SpatialPixels          sp  
#> Warning: input looks like longitude/latitude data, assuming +proj=longlat +datum=WGS84
#> Warning: input looks like longitude/latitude data, assuming +proj=longlat +datum=WGS84
#>         coordinates                       date dx          dy     dist dt
#> 1    (1, -1.040579) 2026-11-29 18:29:06.570075  1  2.06051285 2.290352  1
#> 2     (2, 1.019934) 2026-11-29 18:29:07.570075  1 -1.72201572 1.991316  1
#> 3    (3, -0.702082) 2026-11-29 18:29:08.570075  1  1.67539775 1.951143  1
#> 4    (4, 0.9733158) 2026-11-29 18:29:09.570075  1 -1.05013343 1.450097  1
#> 5  (5, -0.07681765) 2026-11-29 18:29:10.570075 NA          NA       NA NA
#> 6    (6, 0.8929249) 2026-11-29 18:29:11.570075  1 -1.67042801 1.946877  1
#> 7   (7, -0.7775031) 2026-11-29 18:29:12.570075  1  1.21430019 1.573062  1
#> 8    (8, 0.4367971) 2026-11-29 18:29:13.570075  1 -0.02335317 1.000273  1
#> 9    (9, 0.4134439) 2026-11-29 18:29:14.570075  1  0.56289784 1.147543  1
#> 10  (10, 0.9763418) 2026-11-29 18:29:15.570075 NA          NA       NA NA
#>          R2n   abs.angle  rel.angle id burst
#> 1   0.000000  1.11896472         NA  1     1
#> 2   5.245713 -1.04467784 -2.1636426  1     1
#> 3   4.114580  1.03267912  2.0773570  1     1
#> 4  13.055773 -0.80984703 -1.8425262  1     1
#> 5  16.928836          NA         NA  1     1
#> 6   0.000000 -1.03137083         NA  2     2
#> 7   3.790330  0.88187779  1.9132486  2     2
#> 8   4.208053 -0.02334893 -0.9052267  2     2
#> 9   9.229902  0.51269162  0.5360406  2     2
#> 10 16.006958          NA         NA  2     2
```
