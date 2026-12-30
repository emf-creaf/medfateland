# CLAUDE.md

This file provides guidance to Claude Code (claude.ai/code) when working
with code in this repository.

medfateland is an R package (with Rcpp C++ code) that runs the
stand-level forest models of **medfate** over sets of points or
watershed grids, optionally in parallel, adding lateral water transfer,
seed dispersal and management scenarios.

## Commands

Run from the package root:

``` bash
Rscript -e 'devtools::document()'                      # regenerate NAMESPACE, man/ and RcppExports
Rscript -e 'devtools::load_all()'                      # compile and load
Rscript -e 'devtools::test()'                          # all tests
Rscript -e 'devtools::test(filter = "^land_day$")'     # one file (tests/testthat/test_land_day.R)
Rscript -e 'testthat::test_file("tests/testthat/test_land.R", desc = "Overland routing can be estimated", package = "medfateland", load_package = "source")'  # one test
Rscript -e 'devtools::check()'                         # R CMD check (what CI runs, on pushes and PRs to main)
R CMD INSTALL .
```

- `NAMESPACE`, `man/`, `R/RcppExports.R` and `src/RcppExports.cpp` are
  generated; edit the roxygen comments or `// [[Rcpp::export]]`
  attributes instead. `README.md` is generated from `README.Rmd`.
- Parallel code paths start
  [`parallel::makeCluster`](https://rdrr.io/r/parallel/makeCluster.html)
  workers, which load the *installed* medfateland. Reinstall before
  testing changes with `parallelize = TRUE`; `load_all()` is not enough.
- `test_old_version_input_objects.R` runs only outside CI/CRAN and
  writes `initialized_objects/{ifn,ws}_init_<medfate version>.rds` as a
  side effect. These files are the fixtures for backwards-compatibility
  tests of stored `state` objects.
- `test_initialisation.R` reads a file under `~/mcaceres_work`, so it
  only works on the maintainer’s machine (it is skipped if `mdbtools` or
  `forestables` are not installed).
- New exported functions need an entry in `_pkgdown.yml`. User-visible
  changes are recorded in `NEWS.md` under the current version.

## Relationship with medfate

medfate and medfateland evolve together, so many changes span both
repositories, and an up-to-date medfate must be installed (minimum
version in `DESCRIPTION`).

- This package calls many medfate internals with `medfate:::`
  (e.g. `.nextYearForest`, `.createTreeTable`, `.defineSPWBDailyOutput`,
  `.spwbInputVersionUpdate`). Changes to them in medfate can break this
  package without notice.
- In watershed simulations, local cell processes and overland
  runoff/runon are **not** in this repository: they run in the C++ class
  `watershed_runner`, exposed as `medfate::runners$watershed_runner`
  (`src/medfate_runners.cpp` in medfate). The large commented blocks in
  `src/tetis.cpp` and `src/spwbland.cpp` are the former local
  implementation.
- meteoland provides the weather interpolation.

## Architecture

### Central data structure

Every simulation function takes an `sf` object with one row per stand or
cell. Columns include `elevation`, `slope`, `aspect`, `land_cover_type`
and the list columns `forest`, `soil` and `state`. Watershed simulations
also use `snowpack`, `aquifer`, `depth_to_bedrock`,
`bedrock_conductivity` and `bedrock_porosity`. Optional per-row columns
modify behaviour: `crop_factor`, `local_control`, `meteo`, `result_cell`
(store daily results for that cell) and `management_arguments`.

`land_cover_type` determines the class of `state` and therefore the
local model:

| land cover              | `state` class                |
|-------------------------|------------------------------|
| wildland                | `spwbInput` or `growthInput` |
| agriculture             | `aspwbInput`                 |
| rock, artificial, water | `nswbInput`                  |

[`initialize_landscape()`](https://emf-creaf.github.io/medfateland/reference/initialize_landscape.md)
builds `state`, reusing existing objects of the right class unless
`replace = TRUE`, and upgrading those created by older medfate versions.
[`update_landscape()`](https://emf-creaf.github.io/medfateland/reference/update_landscape.md)
copies the final state of a simulation back into the input so that runs
can be chained.

Weather (`meteo`) can be a data frame shared by all cells, a meteoland
interpolator (`stars`), a list of interpolators, or a `meteo` column in
the `sf`. Any code handling weather has to support all four.

### Simulation families

- **Spatially uncoupled** (`*_spatial`, `*_spatial_day`;
  `R/model_spatial.R`, `R/model_spatial_day.R`): each stand is an
  independent call to a medfate function via `.f_spatial()`. Errors in a
  stand are caught and stored in its result rather than stopping the
  run.
- **Scenarios** (`fordyn_scenario`; `R/fordyn_scenario.R`): a yearly
  loop over stands that allocates harvest among management units to meet
  demand (“bottom-up”, “input_rate” or “input_demand”), with optional
  dispersal and fire regimes. Its output can be passed as input to
  continue the run.
- **Watershed** (`*_land`, `*_land_day`; `R/model_land.R`): cells of a
  raster `r`, coupled through water flows.

### Watershed simulation flow

[`spwb_land()`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md)
/
[`growth_land()`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md)
→ `.simulate_land()`, which checks inputs, computes routing
(`R/overland_routing.R`), initializes state, and calls
`.simulate_land_inner()` for the whole watershed or for each
subwatershed (the unit of parallelization), then merges results and runs
channel routing (`src/tetis_channel.cpp`).

`.simulate_land_inner()` holds the daily loop. For the TETIS model,
`.watershedDayTetis()` runs, in this order: interflow (`src/tetis.cpp`),
local cells and overland flow (`watershed_runner`), baseflow, and deep
aquifer loss.

[`fordyn_land()`](https://emf-creaf.github.io/medfateland/reference/spwb_land.md)
calls `.simulate_land("growth_land", ...)` once per year and then does
seed dispersal, management, recruitment and resprouting in R. This
duplicates logic that uncoupled simulations get from
[`medfate::fordyn()`](https://emf-creaf.github.io/medfate/reference/fordyn.html),
so behaviour changes in one usually need checking in the other.
`.simulate_land_day()` likewise has its own copy of the checks and
initialization.

Points to watch:

- C++ functions modify R objects **in place** (`y`, its state objects,
  and the daily output). `.simulate_land()` calls
  [`rlang::duplicate()`](https://rlang.r-lib.org/reference/duplicate.html)
  on its input to protect the user’s objects; keep this in new entry
  points.
- Snowpack is held both in the `snowpack` column and inside each
  `state`, synchronized by `.copySnowpackToSoil()` /
  `.copySnowpackFromSoil()`.
- Water balance variables are defined in several places that must agree:
  the `WBCOM_*` column indices (copied in `src/spwbland.h`,
  `src/spwbland.cpp` and medfate’s `src/spwbland_const.h`, whose
  `watershed_runner` fills the columns by index), `createDayOutput()` in
  `src/spwbland.cpp`, `.vars_*()` in `R/model_land_utils.R`, and the
  balance data frames in `.simulate_land_inner()`. The same applies to
  the stand, fire hazard, carbon and biomass blocks.
- SERGHEI, the alternative `watershed_model`, is incomplete: the C++ is
  guarded by `#if SERGHEI_COUPLING` with a hard-coded include path, and
  the daily call in `.watershedDaySerghei()` is commented out. TETIS is
  the working model. The untracked `serghei/` directory is an external
  source tree.
