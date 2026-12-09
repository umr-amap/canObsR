# RGB spectral indices available in aggregate_mosaics()

GCC, RCC, BCC, ExG, ExR, ExGR, GLI, VARI, NGRDI, NDYI, MGRVI, RGBVI,
TGI, CIVE, VEG, BI and SAT (see the section Indices of
[`aggregate_mosaics()`](https://umr-amap.github.io/canobsR/reference/aggregate_mosaics.md)
for the formulas and references).

## Usage

``` r
rgb_indices()
```

## Value

A data.frame: `name`, `formula` (R, G, B: digital numbers of the bands;
r, g, b: chromatic coordinates, e.g. g = G / (R + G + B)) and
`reference`.

## Examples

``` r
if (FALSE) { # \dontrun{
rgb_indices()
} # }
```
