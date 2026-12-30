# Computing time estimates

## About this vignette

The aim of this vignette is to provide users with a rough estimation of
computing times for simulation models included in package
**medfateland**.

The results presented here were obtained using **30 days of simulation**
with the **example watershed** (66 grid cells) on a laptop (32 GiB
memory and Intel® Core™ Ultra 9 185H × 22) with Ubuntu Linux OS 26.04.1
LTS.

Both [`spwb()`](https://emf-creaf.github.io/medfate/reference/spwb.html)
and
[`growth()`](https://emf-creaf.github.io/medfate/reference/growth.html)
simulation functions are tested. Combinations of submodel choices are
tested for the bulk soil water movement (`single` or `dual`), the
transpiration model (`Granier` or `Sureau`) and rhizosphereOverlap
(`total` or `partial`). Different inputs are tested, depending on forest
complexity: original forest inventory (most detailed); trees and shrubs
aggregated to size classes; or simplifying the tree and shrub layers to
their dominant species.

## Table of computational times

Computational times were estimated using
[`system.time()`](https://rdrr.io/r/base/system.time.html), are in
**seconds** and are shown by **medfate** package version.

    ## Warning in dplyr::left_join(df_res, df_res_i, by = c("model", "transpirationMode", : Detected an unexpected many-to-many relationship between `x` and `y`.
    ## ℹ Row 1 of `x` matches multiple rows in `y`.
    ## ℹ Row 1 of `y` matches multiple rows in `x`.
    ## ℹ If a many-to-many relationship is expected, set `relationship =
    ##   "many-to-many"` to silence this warning.

| function | transpirationMode | soilDomains | rhizosphereOverlap | nput.x | days.x | X5.2.1 | nput.y | days.y | X5.3.0 |
|:---|:---|:---|:---|:---|---:|---:|:---|---:|---:|
| spwb | Granier | single | total | dominant species | 30 | 0.395 | dominant species | 30 | 0.455 |
| spwb | Granier | single | total | dominant species | 30 | 0.395 | size classes | 30 | 0.330 |
| spwb | Granier | single | total | dominant species | 30 | 0.395 | original inventory | 30 | 0.346 |
| spwb | Granier | dual | total | dominant species | 30 | 0.446 | dominant species | 30 | 0.305 |
| spwb | Granier | dual | total | dominant species | 30 | 0.446 | size classes | 30 | 0.359 |
| spwb | Granier | dual | total | dominant species | 30 | 0.446 | original inventory | 30 | 0.345 |
| spwb | Granier | single | total | size classes | 30 | 0.460 | dominant species | 30 | 0.455 |
| spwb | Granier | single | total | size classes | 30 | 0.460 | size classes | 30 | 0.330 |
| spwb | Granier | single | total | size classes | 30 | 0.460 | original inventory | 30 | 0.346 |
| spwb | Granier | dual | total | size classes | 30 | 0.520 | dominant species | 30 | 0.305 |
| spwb | Granier | dual | total | size classes | 30 | 0.520 | size classes | 30 | 0.359 |
| spwb | Granier | dual | total | size classes | 30 | 0.520 | original inventory | 30 | 0.345 |
| spwb | Granier | single | total | original inventory | 30 | 0.556 | dominant species | 30 | 0.455 |
| spwb | Granier | single | total | original inventory | 30 | 0.556 | size classes | 30 | 0.330 |
| spwb | Granier | single | total | original inventory | 30 | 0.556 | original inventory | 30 | 0.346 |
| spwb | Granier | dual | total | original inventory | 30 | 0.522 | dominant species | 30 | 0.305 |
| spwb | Granier | dual | total | original inventory | 30 | 0.522 | size classes | 30 | 0.359 |
| spwb | Granier | dual | total | original inventory | 30 | 0.522 | original inventory | 30 | 0.345 |
| spwb | Granier | single | partial | dominant species | 30 | 0.495 | dominant species | 30 | 0.327 |
| spwb | Granier | single | partial | dominant species | 30 | 0.495 | size classes | 30 | 0.773 |
| spwb | Granier | single | partial | dominant species | 30 | 0.495 | original inventory | 30 | 1.081 |
| spwb | Granier | dual | partial | dominant species | 30 | 0.574 | dominant species | 30 | 0.355 |
| spwb | Granier | dual | partial | dominant species | 30 | 0.574 | size classes | 30 | 0.884 |
| spwb | Granier | dual | partial | dominant species | 30 | 0.574 | original inventory | 30 | 1.232 |
| spwb | Granier | single | partial | size classes | 30 | 2.940 | dominant species | 30 | 0.327 |
| spwb | Granier | single | partial | size classes | 30 | 2.940 | size classes | 30 | 0.773 |
| spwb | Granier | single | partial | size classes | 30 | 2.940 | original inventory | 30 | 1.081 |
| spwb | Granier | dual | partial | size classes | 30 | 3.699 | dominant species | 30 | 0.355 |
| spwb | Granier | dual | partial | size classes | 30 | 3.699 | size classes | 30 | 0.884 |
| spwb | Granier | dual | partial | size classes | 30 | 3.699 | original inventory | 30 | 1.232 |
| spwb | Granier | single | partial | original inventory | 30 | 3.105 | dominant species | 30 | 0.327 |
| spwb | Granier | single | partial | original inventory | 30 | 3.105 | size classes | 30 | 0.773 |
| spwb | Granier | single | partial | original inventory | 30 | 3.105 | original inventory | 30 | 1.081 |
| spwb | Granier | dual | partial | original inventory | 30 | 3.886 | dominant species | 30 | 0.355 |
| spwb | Granier | dual | partial | original inventory | 30 | 3.886 | size classes | 30 | 0.884 |
| spwb | Granier | dual | partial | original inventory | 30 | 3.886 | original inventory | 30 | 1.232 |
| spwb | Sureau | single | total | dominant species | 30 | 1.769 | dominant species | 30 | 1.234 |
| spwb | Sureau | single | total | dominant species | 30 | 1.769 | size classes | 30 | 6.010 |
| spwb | Sureau | single | total | dominant species | 30 | 1.769 | original inventory | 30 | 9.000 |
| spwb | Sureau | dual | total | dominant species | 30 | 1.822 | dominant species | 30 | 1.211 |
| spwb | Sureau | dual | total | dominant species | 30 | 1.822 | size classes | 30 | 5.988 |
| spwb | Sureau | dual | total | dominant species | 30 | 1.822 | original inventory | 30 | 8.973 |
| spwb | Sureau | single | total | size classes | 30 | 13.942 | dominant species | 30 | 1.234 |
| spwb | Sureau | single | total | size classes | 30 | 13.942 | size classes | 30 | 6.010 |
| spwb | Sureau | single | total | size classes | 30 | 13.942 | original inventory | 30 | 9.000 |
| spwb | Sureau | dual | total | size classes | 30 | 13.932 | dominant species | 30 | 1.211 |
| spwb | Sureau | dual | total | size classes | 30 | 13.932 | size classes | 30 | 5.988 |
| spwb | Sureau | dual | total | size classes | 30 | 13.932 | original inventory | 30 | 8.973 |
| spwb | Sureau | single | total | original inventory | 30 | 13.982 | dominant species | 30 | 1.234 |
| spwb | Sureau | single | total | original inventory | 30 | 13.982 | size classes | 30 | 6.010 |
| spwb | Sureau | single | total | original inventory | 30 | 13.982 | original inventory | 30 | 9.000 |
| spwb | Sureau | dual | total | original inventory | 30 | 13.934 | dominant species | 30 | 1.211 |
| spwb | Sureau | dual | total | original inventory | 30 | 13.934 | size classes | 30 | 5.988 |
| spwb | Sureau | dual | total | original inventory | 30 | 13.934 | original inventory | 30 | 8.973 |
| spwb | Sureau | single | partial | dominant species | 30 | 1.865 | dominant species | 30 | 1.211 |
| spwb | Sureau | single | partial | dominant species | 30 | 1.865 | size classes | 30 | 8.807 |
| spwb | Sureau | single | partial | dominant species | 30 | 1.865 | original inventory | 30 | 17.049 |
| spwb | Sureau | dual | partial | dominant species | 30 | 1.959 | dominant species | 30 | 1.220 |
| spwb | Sureau | dual | partial | dominant species | 30 | 1.959 | size classes | 30 | 8.977 |
| spwb | Sureau | dual | partial | dominant species | 30 | 1.959 | original inventory | 30 | 17.220 |
| spwb | Sureau | single | partial | size classes | 30 | 25.191 | dominant species | 30 | 1.211 |
| spwb | Sureau | single | partial | size classes | 30 | 25.191 | size classes | 30 | 8.807 |
| spwb | Sureau | single | partial | size classes | 30 | 25.191 | original inventory | 30 | 17.049 |
| spwb | Sureau | dual | partial | size classes | 30 | 26.110 | dominant species | 30 | 1.220 |
| spwb | Sureau | dual | partial | size classes | 30 | 26.110 | size classes | 30 | 8.977 |
| spwb | Sureau | dual | partial | size classes | 30 | 26.110 | original inventory | 30 | 17.220 |
| spwb | Sureau | single | partial | original inventory | 30 | 25.285 | dominant species | 30 | 1.211 |
| spwb | Sureau | single | partial | original inventory | 30 | 25.285 | size classes | 30 | 8.807 |
| spwb | Sureau | single | partial | original inventory | 30 | 25.285 | original inventory | 30 | 17.049 |
| spwb | Sureau | dual | partial | original inventory | 30 | 26.133 | dominant species | 30 | 1.220 |
| spwb | Sureau | dual | partial | original inventory | 30 | 26.133 | size classes | 30 | 8.977 |
| spwb | Sureau | dual | partial | original inventory | 30 | 26.133 | original inventory | 30 | 17.220 |
| growth | Granier | single | total | dominant species | 30 | 0.485 | dominant species | 30 | 0.307 |
| growth | Granier | single | total | dominant species | 30 | 0.485 | size classes | 30 | 0.396 |
| growth | Granier | single | total | dominant species | 30 | 0.485 | original inventory | 30 | 0.451 |
| growth | Granier | dual | total | dominant species | 30 | 0.551 | dominant species | 30 | 0.316 |
| growth | Granier | dual | total | dominant species | 30 | 0.551 | size classes | 30 | 0.570 |
| growth | Granier | dual | total | dominant species | 30 | 0.551 | original inventory | 30 | 0.519 |
| growth | Granier | single | total | size classes | 30 | 0.631 | dominant species | 30 | 0.307 |
| growth | Granier | single | total | size classes | 30 | 0.631 | size classes | 30 | 0.396 |
| growth | Granier | single | total | size classes | 30 | 0.631 | original inventory | 30 | 0.451 |
| growth | Granier | dual | total | size classes | 30 | 0.779 | dominant species | 30 | 0.316 |
| growth | Granier | dual | total | size classes | 30 | 0.779 | size classes | 30 | 0.570 |
| growth | Granier | dual | total | size classes | 30 | 0.779 | original inventory | 30 | 0.519 |
| growth | Granier | single | total | original inventory | 30 | 0.717 | dominant species | 30 | 0.307 |
| growth | Granier | single | total | original inventory | 30 | 0.717 | size classes | 30 | 0.396 |
| growth | Granier | single | total | original inventory | 30 | 0.717 | original inventory | 30 | 0.451 |
| growth | Granier | dual | total | original inventory | 30 | 0.760 | dominant species | 30 | 0.316 |
| growth | Granier | dual | total | original inventory | 30 | 0.760 | size classes | 30 | 0.570 |
| growth | Granier | dual | total | original inventory | 30 | 0.760 | original inventory | 30 | 0.519 |
| growth | Granier | single | partial | dominant species | 30 | 0.611 | dominant species | 30 | 0.347 |
| growth | Granier | single | partial | dominant species | 30 | 0.611 | size classes | 30 | 0.816 |
| growth | Granier | single | partial | dominant species | 30 | 0.611 | original inventory | 30 | 1.152 |
| growth | Granier | dual | partial | dominant species | 30 | 0.666 | dominant species | 30 | 0.369 |
| growth | Granier | dual | partial | dominant species | 30 | 0.666 | size classes | 30 | 0.940 |
| growth | Granier | dual | partial | dominant species | 30 | 0.666 | original inventory | 30 | 1.270 |
| growth | Granier | single | partial | size classes | 30 | 3.421 | dominant species | 30 | 0.347 |
| growth | Granier | single | partial | size classes | 30 | 3.421 | size classes | 30 | 0.816 |
| growth | Granier | single | partial | size classes | 30 | 3.421 | original inventory | 30 | 1.152 |
| growth | Granier | dual | partial | size classes | 30 | 4.370 | dominant species | 30 | 0.369 |
| growth | Granier | dual | partial | size classes | 30 | 4.370 | size classes | 30 | 0.940 |
| growth | Granier | dual | partial | size classes | 30 | 4.370 | original inventory | 30 | 1.270 |
| growth | Granier | single | partial | original inventory | 30 | 3.654 | dominant species | 30 | 0.347 |
| growth | Granier | single | partial | original inventory | 30 | 3.654 | size classes | 30 | 0.816 |
| growth | Granier | single | partial | original inventory | 30 | 3.654 | original inventory | 30 | 1.152 |
| growth | Granier | dual | partial | original inventory | 30 | 4.236 | dominant species | 30 | 0.369 |
| growth | Granier | dual | partial | original inventory | 30 | 4.236 | size classes | 30 | 0.940 |
| growth | Granier | dual | partial | original inventory | 30 | 4.236 | original inventory | 30 | 1.270 |
| growth | Sureau | single | total | dominant species | 30 | 4.903 | dominant species | 30 | 3.054 |
| growth | Sureau | single | total | dominant species | 30 | 4.903 | size classes | 30 | 21.480 |
| growth | Sureau | single | total | dominant species | 30 | 4.903 | original inventory | 30 | 30.887 |
| growth | Sureau | dual | total | dominant species | 30 | 4.946 | dominant species | 30 | 3.099 |
| growth | Sureau | dual | total | dominant species | 30 | 4.946 | size classes | 30 | 21.975 |
| growth | Sureau | dual | total | dominant species | 30 | 4.946 | original inventory | 30 | 30.491 |
| growth | Sureau | single | total | size classes | 30 | 48.862 | dominant species | 30 | 3.054 |
| growth | Sureau | single | total | size classes | 30 | 48.862 | size classes | 30 | 21.480 |
| growth | Sureau | single | total | size classes | 30 | 48.862 | original inventory | 30 | 30.887 |
| growth | Sureau | dual | total | size classes | 30 | 49.353 | dominant species | 30 | 3.099 |
| growth | Sureau | dual | total | size classes | 30 | 49.353 | size classes | 30 | 21.975 |
| growth | Sureau | dual | total | size classes | 30 | 49.353 | original inventory | 30 | 30.491 |
| growth | Sureau | single | total | original inventory | 30 | 49.595 | dominant species | 30 | 3.054 |
| growth | Sureau | single | total | original inventory | 30 | 49.595 | size classes | 30 | 21.480 |
| growth | Sureau | single | total | original inventory | 30 | 49.595 | original inventory | 30 | 30.887 |
| growth | Sureau | dual | total | original inventory | 30 | 52.648 | dominant species | 30 | 3.099 |
| growth | Sureau | dual | total | original inventory | 30 | 52.648 | size classes | 30 | 21.975 |
| growth | Sureau | dual | total | original inventory | 30 | 52.648 | original inventory | 30 | 30.491 |
| growth | Sureau | single | partial | dominant species | 30 | 5.537 | dominant species | 30 | 3.070 |
| growth | Sureau | single | partial | dominant species | 30 | 5.537 | size classes | 30 | 23.736 |
| growth | Sureau | single | partial | dominant species | 30 | 5.537 | original inventory | 30 | 37.843 |
| growth | Sureau | dual | partial | dominant species | 30 | 5.175 | dominant species | 30 | 3.080 |
| growth | Sureau | dual | partial | dominant species | 30 | 5.175 | size classes | 30 | 23.334 |
| growth | Sureau | dual | partial | dominant species | 30 | 5.175 | original inventory | 30 | 37.636 |
| growth | Sureau | single | partial | size classes | 30 | 56.697 | dominant species | 30 | 3.070 |
| growth | Sureau | single | partial | size classes | 30 | 56.697 | size classes | 30 | 23.736 |
| growth | Sureau | single | partial | size classes | 30 | 56.697 | original inventory | 30 | 37.843 |
| growth | Sureau | dual | partial | size classes | 30 | 56.765 | dominant species | 30 | 3.080 |
| growth | Sureau | dual | partial | size classes | 30 | 56.765 | size classes | 30 | 23.334 |
| growth | Sureau | dual | partial | size classes | 30 | 56.765 | original inventory | 30 | 37.636 |
| growth | Sureau | single | partial | original inventory | 30 | 54.613 | dominant species | 30 | 3.070 |
| growth | Sureau | single | partial | original inventory | 30 | 54.613 | size classes | 30 | 23.736 |
| growth | Sureau | single | partial | original inventory | 30 | 54.613 | original inventory | 30 | 37.843 |
| growth | Sureau | dual | partial | original inventory | 30 | 58.200 | dominant species | 30 | 3.080 |
| growth | Sureau | dual | partial | original inventory | 30 | 58.200 | size classes | 30 | 23.334 |
| growth | Sureau | dual | partial | original inventory | 30 | 58.200 | original inventory | 30 | 37.636 |
