# Updates the state of a landscape object

Updates the state of a spatial object 'x' according to the final state
in simulation outcome 'y'

## Usage

``` r
update_landscape(
  x,
  y,
  columns = c("state", "soil", "forest", "management_arguments", "aquifer", "snowpack",
    "outlet_backlog")
)
```

## Arguments

- x:

  An object of class
  [`sf`](https://r-spatial.github.io/sf/reference/sf.html) with the
  corresponding landscape columns.

- y:

  The object resulting of a simulation previously carried on `x` using
  [`spwb_spatial`](https://emf-creaf.github.io/medfateland/reference/spwb_spatial.md),
  [`growth_spatial`](https://emf-creaf.github.io/medfateland/reference/spwb_spatial.md),
  [`spwb_land`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md),
  etc.

- columns:

  String vector with the names of columns to be modified

## Value

An object of class
[`sf`](https://r-spatial.github.io/sf/reference/sf.html) with modified
state variables.

## See also

[`spwb_spatial`](https://emf-creaf.github.io/medfateland/reference/spwb_spatial.md),
[`spwb_spatial_day`](https://emf-creaf.github.io/medfateland/reference/spwb_spatial_day.md),
[`spwb_land`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md)

## Author

Miquel De Cáceres Ainsa, CREAF.

## Examples

``` r
# \donttest{
# Load example landscape data
data("example_ifn")
  
# Load example meteo data frame from package meteoland
data("examplemeteo")
  
# Load default medfate parameters
data("SpParamsMED")

# Select three stands
x <- example_ifn[1:3, ]

# Simulate water balance for the first ten days
res1 <- spwb_spatial(x, SpParamsMED, examplemeteo[1:10, ])
#> 
#> ── Simulation of model 'spwb' ──────────────────────────────────────────────────
#> ℹ Checking sf input
#> ✔ Checking sf input [5ms]
#> 
#> ℹ Checking meteo object input
#> ✔ Checking meteo object input [8ms]
#> 
#> ℹ Creating 3 input objects for model 'spwb'
#> ✔ Creating 3 input objects for model 'spwb' [43ms]
#> 
#> ℹ Performing 'spwb' simulations on 3 locations
#> ✔ Performing 'spwb' simulations on 3 locations [4ms]
#> 
#> ✔ No simulation errors detected

# Update the landscape with the final state of the simulation
x_updated <- update_landscape(x, res1)

# Continue the simulation for the following ten days
res2 <- spwb_spatial(x_updated, SpParamsMED, examplemeteo[11:20, ])
#> 
#> ── Simulation of model 'spwb' ──────────────────────────────────────────────────
#> ℹ Checking sf input
#> ✔ Checking sf input [5ms]
#> 
#> ℹ Checking meteo object input
#> ℹ All input objects are already available for 'spwb'
#> ℹ Checking meteo object input

#> ✔ Checking meteo object input [9ms]
#> 
#> ℹ Performing 'spwb' simulations on 3 locations
#> ✔ Performing 'spwb' simulations on 3 locations [41ms]
#> 
#> ✔ No simulation errors detected

# Update soil only, leaving other columns unmodified
x_soil <- update_landscape(x, res1, columns = "soil")
# }
```
