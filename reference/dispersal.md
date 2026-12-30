# Seed production, dispersal and seed bank dynamics

Simulates seed bank mortality, seed production and dispersal among
stands

## Usage

``` r
dispersal(
  sf,
  SpParams,
  local_control = medfate::defaultControl(),
  distance_step = 25,
  maximum_dispersal_distance = 3000,
  min_percent = 1,
  stochastic_resampling = FALSE,
  progress = TRUE
)
```

## Arguments

- sf:

  An object of class
  [`sf`](https://r-spatial.github.io/sf/reference/sf.html) using a UTM
  projection (to measure distances in m) and with the following columns:

  - `geometry`: Spatial geometry.

  - `forest`: Objects of class
    [`forest`](https://emf-creaf.github.io/medfate/reference/forest.html).

- SpParams:

  A data frame with species parameters (see
  [`SpParamsMED`](https://emf-creaf.github.io/medfate/reference/SpParams.html)).

- local_control:

  A list of control parameters (see
  [`defaultControl`](https://emf-creaf.github.io/medfate/reference/defaultControl.html))

- distance_step:

  Distance step in meters.

- maximum_dispersal_distance:

  Maximum dispersal distance in meters.

- min_percent:

  A minimum percent of seed bank to retain entry in `seedBank` element
  of `forest`.

- stochastic_resampling:

  A flag to indicate that stochastic resampling of stands is performed.

- progress:

  Boolean flag to display progress information.

## Value

A list with forest objects (for wildland cover type) containing a
modified seed bank

## Details

The input 'sf' object has to be in a Universal Transverse Mercator (UTM)
coordinate system (or any other projection using meters as length unit)
for appropriate function behavior.

Dispersal kernel follows Clark et al. (1999) and potential seed donors
(neighbors) are defined up to a given grid distance order. A maximum
value of 100% seed bank refill is attained for species with seed
production in all seed donors and the local cell.

## References

Clark et al. (1999). Seed dispersal near and far: Patterns across
temperate and tropical forests. Ecology 80(5):1475-1494

## See also

[`fordyn_land`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md)

## Author

Miquel De Cáceres Ainsa, CREAF.

Roberto Molowny-Horas, CREAF.

## Examples

``` r
# \donttest{
data(example_watershed)
data(SpParamsMED)

# Transform to UTM31
example_watershed_utm31 <- sf::st_transform(example_watershed, crs = 32631)

# Estimate seed production and dispersal over the watershed
seedbank_list <- dispersal(example_watershed_utm31, SpParamsMED)
#> ℹ Seed bank mortality
#> ✔ Seed bank mortality [7ms]
#> 
#> ℹ Seed production
#> ✔ Seed production [13ms]
#> 
#> ℹ Kernel estimation
#> ✔ Kernel estimation [10ms]
#> 
#> ℹ Seed dispersal
#> ✔ Seed dispersal [18ms]
#> 

seedbank_list[[1]]
#>                   Species   Percent
#> 1          Acer campestre  2.609467
#> 2     Colutea arborescens 12.541382
#> 3     Coriaria myrtifolia  2.160571
#> 4        Cornus sanguinea  1.780572
#> 5        Corylus avellana  1.780572
#> 6          Crataegus spp.  2.523066
#> 7       Cytisus scoparius 11.229625
#> 8             Daphne spp.  2.528798
#> 9          Dorycnium spp. 32.954534
#> 10           Genista spp. 53.580031
#> 11           Hedera helix 17.444832
#> 12     Juniperus communis 11.075669
#> 13         Lavandula spp.  1.862964
#> 14      Ligustrum vulgare 22.069434
#> 15          Lonicera spp. 15.387128
#> 16 Phillyrea angustifolia  5.495999
#> 17       Pinus halepensis  4.347152
#> 18            Pinus nigra 17.525038
#> 19       Pinus sylvestris 28.443155
#> 20     Pistacia lentiscus  5.097218
#> 21           Populus spp.  1.780572
#> 22      Quercus coccifera 34.368861
#> 23        Quercus faginea 21.501462
#> 24           Quercus ilex  6.275634
#> 25           Rhamnus spp.  2.452531
#> 26             Ribes spp. 10.246775
#> 27              Rosa spp. 20.012065
#> 28             Rubus spp. 64.934388
#> 29             Salix spp.  1.780572
#> 30      Salvia rosmarinus 48.538792
#> 31              Ulex spp.  2.434838
#> 32          Viburnum spp. 19.826507

# Transform to UTM31
example_ifn_utm31 <- sf::st_transform(example_ifn, crs = 32631)

# Estimate seed production and dispersal over the set of forest inventory plots
seedbank_list <- dispersal(example_ifn_utm31, SpParamsMED)
#> ℹ Seed bank mortality
#> ✔ Seed bank mortality [13ms]
#> 
#> ℹ Seed production
#> ✔ Seed production [15ms]
#> 
#> ℹ Kernel estimation
#> ✔ Kernel estimation [9ms]
#> 
#> ℹ Seed dispersal
#> ✔ Seed dispersal [27ms]
#> 

seedbank_list[[1]]
#>                   Species   Percent
#> 1          Acer campestre  3.940658
#> 2      Buxus sempervirens  1.108031
#> 3     Colutea arborescens 63.004756
#> 4     Coriaria myrtifolia  3.622573
#> 5        Cornus sanguinea  2.430009
#> 6        Corylus avellana  2.430009
#> 7          Crataegus spp.  5.838223
#> 8       Cytisus scoparius 65.596057
#> 9             Daphne spp.  3.940658
#> 10         Dorycnium spp.  2.181873
#> 11           Genista spp. 78.493276
#> 12           Hedera helix 70.959889
#> 13     Juniperus communis 63.763759
#> 14         Lavandula spp.  1.823422
#> 15      Ligustrum vulgare 74.740949
#> 16          Lonicera spp. 64.897261
#> 17 Phillyrea angustifolia  3.696767
#> 18       Pinus halepensis  8.255366
#> 19            Pinus nigra 15.099544
#> 20       Pinus sylvestris 84.604044
#> 21     Pistacia lentiscus  3.108995
#> 22           Populus spp.  2.999072
#> 23      Quercus coccifera 77.850391
#> 24        Quercus faginea 73.109076
#> 25           Quercus ilex  4.747686
#> 26           Rhamnus spp.  4.771654
#> 27             Ribes spp. 63.995074
#> 28              Rosa spp. 73.173948
#> 29             Rubus spp. 89.982653
#> 30             Salix spp.  2.430009
#> 31      Salvia rosmarinus 14.601603
#> 32             Tilia spp.  1.510649
#> 33              Ulex spp.  2.855175
#> 34          Viburnum spp. 76.934317
# }
```
