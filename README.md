# cbppanel

<!-- badges: start -->
[![R-CMD-check](https://github.com/adebayomoses/cbppanel/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/adebayomoses/cbppanel/actions/workflows/R-CMD-check.yaml)
[![Codecov test coverage](https://codecov.io/gh/adebayomoses/cbppanel/graph/badge.svg)](https://app.codecov.io/gh/adebayomoses/cbppanel)
[![r-universe](https://adebayomoses.r-universe.dev/badges/cbppanel)](https://adebayomoses.r-universe.dev/cbppanel)
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25060274.svg)](https://doi.org/10.5281/zenodo.25060274)
[![Project Status: Active - The project has reached a stable, usable
state and is being actively
developed.](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
<!-- badges: end -->

**cbppanel** builds county-by-year panels of U.S. manufacturing employment
and establishments from the Census Bureau's County Business Patterns (CBP),
and pairs of contiguous counties that straddle state borders, with state
Renewable Portfolio Standard (RPS) measures from
[rpspanel](https://CRAN.R-project.org/package=rpspanel) attached. It is
designed for cross-border research designs, such as testing whether state
energy policy moves manufacturing to neighbouring states.

![Map of U.S. counties on a state border, coloured by whether their state had an RPS in force in 2022](man/figures/README-border-map.png)

## What it does

| Function | Returns |
|---|---|
| `cbp_county_panel()` | County × year × industry panel: total, energy-intensive and other manufacturing (optionally all 21 three-digit subsectors) |
| `build_border_panel()` | Stacked cross-border county pairs with outcomes and RPS measures for each county's own and neighbouring state |
| `fetch_efsy()` | Imputed, NAICS-harmonised county employment, 1975–2016 (Eckert, Fort, Schott & Yang) |
| `fetch_cbp()` | Published Census county files, 1998 onward (employment, establishments, flags) |
| `county_adjacency()`, `border_pairs()` | Census county adjacency file and cross-state pairs |
| `cbp_industries()`, `cbp_sources()` | Industry definitions and data citations |

No API key is needed. Downloads are cached (see `cbp_cache_dir()`).

## Installation

```r
# install.packages("remotes")
remotes::install_github("adebayomoses/cbppanel")
```

## Example

```r
library(cbppanel)

# County manufacturing panel
county <- cbp_county_panel(1990:2022)

# Cross-border county pairs with RPS adoption and stringency
border <- build_border_panel(1990:2022, panel = county)

# Pair-by-year fixed effects, clustered by state and border segment
# fixest::feols(log1p(emp) ~ rps_adoption | geoid + pair_id^year,
#               data = subset(border, industry == "energy_intensive"),
#               cluster = ~ state + border)
```

The first call downloads the imputed CBP panel (about 340 MB) and takes a
few minutes; later calls use the cache.

Summed over counties, the county panel gives national manufacturing
employment, split into energy-intensive and other industries. The dashed
line marks the switch from the imputed series to the published Census
files:

![Stacked area chart of U.S. manufacturing employment, 1990-2022, energy-intensive and other manufacturing](man/figures/README-national.png)

Each row of the border panel belongs to a pair of neighbouring counties in
different states, so the two sides can be compared year by year. For
example, Cook County, Illinois, which adopted an RPS in 2007, and Lake
County, Indiana, which has none:

![Manufacturing employment in Cook County, IL and Lake County, IN, 1990-2022, log scale](man/figures/README-pair.png)

The code for these figures is in `data-raw/readme_figures.R`.

## Data notes

* **Employment source.** By default, employment comes from the imputed
  series of Eckert et al. up to 2016 and from the published Census files
  from 2017. The Census Bureau switched from suppressing small cells to
  adding noise in 2017, so the two series are built differently: use year
  fixed effects and check results for a break at 2017. The `emp_source`
  column records the source of every row. `emp_source = "census"` uses the
  published files only (1998 onward, with suppressed cells as `NA`).
* **Establishments** come from the published files and are available from
  1998.
* **Energy-intensive industries** default to paper (322), petroleum and coal
  (324), chemicals (325), non-metallic minerals (327) and primary metals
  (331); change them with `energy_intensive =`.
* **Connecticut** is reported by planning region instead of county from
  2022. These units do not match earlier years or the 2010 adjacency file
  and are dropped by default.
* **Suppressed and unpublished cells (2017 on).** In 2017 the published
  files still suppress some cells, and from 2017 cells with very few
  establishments are not published, so subsectors sum to less than the
  total (about 1 million jobs in 2019). By default (`fill = TRUE`), a
  missing county total is interpolated from the county's 2016 total and its
  published totals, and each county's gap between the total and its
  published subsectors is shared across the unpublished subsectors by the
  county's 2016 mix. Filled rows have `emp_imputed = TRUE`; drop them, or use
  `fill = FALSE`, as a robustness check. Establishments are never filled.

## Sources

Run `cbp_sources()` for citations. Please cite Eckert, F., Fort, T. C.,
Schott, P. K., & Yang, N. J. (2021), *Imputing missing values in the US
Census Bureau's County Business Patterns*, NBER Working Paper 26632, when
using the imputed series.
