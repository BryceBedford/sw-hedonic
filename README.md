# What Southwest DC Pays For

A hedonic price model of residential assessed values in the Southwest quadrant of Washington, DC, built from public DC property tax, appraisal, and address data plus ACS tract estimates. The project estimates the implicit prices of housing characteristics, builds a location price index for each census tract, and tests for spatial dependence.

Written for Urban Economics II (Howard University, Fall 2026). The full paper is in [`paper/`](paper/What_Southwest_DC_Pays_For.pdf).

![Tract price index](output/figure1_price_index.png)

## Findings

- **Structure is priced as expected.** Each bedroom adds about 30% to assessed value (about $108,000 at the median home), each bathroom about 22%, and each year of age takes off about 0.9%. Vertical condos are valued 57% below a comparable detached house.
- **Location drives most of the rest.** Holding the house constant, the same property is worth about 2.4 times as much in the Waterfront and Navy Yard tracts as in Bellevue (tract 98.07), and about 5.4 times as much as in tract 109.
- **Race coefficients are really about access.** Tract racial composition looks significant when only structure is controlled, but the effect disappears once distance to Metro is added. The most heavily Black tracts are also the farthest from a station (r = 0.86 across tracts).
- **Values cluster in space.** Model residuals have a Moran's I of 0.26. A spatial lag model (S2SLS) puts the neighbor effect at 0.30 and leaves the bedroom and bathroom prices nearly unchanged.

| Value | Model 2 residuals |
| --- | --- |
| ![Assessed value map](output/figure2a_value_map.png) | ![Residual map](output/figure2b_residual_map.png) |

## Data

| Source | Used for |
| --- | --- |
| DC Integrated Tax System extract | 2026 assessed values, land area, tax payments, use codes |
| DC CAMA (residential and condominium) | Bedrooms, bathrooms, effective year built |
| DC Master Address Repository | Geocoding (98% exact address matches) |
| WMATA station entrances | Distance to the nearest Metro entrance |
| Census tracts (2010) and ACS 2017 5-year | Median household income, % Black, % Hispanic |

The sample is 4,550 residential parcels across 6 census tracts. Download instructions are in [`data/raw/README.md`](data/raw/README.md).

## Methods

- Log-linear hedonic regression with HC1 robust and tract-clustered standard errors (`fixest`)
- Seven specifications, including the assignment's property tax variable, land value, and a sample without garage units
- Tract fixed effects price index, normalized to the parcel-weighted geometric mean
- Predicted values for a standard 2 bed / 2 bath home by building type, with Duan's smearing retransformation
- Moran's I with a 0.15-mile distance band, and a spatial lag model estimated by S2SLS with WX and W²X as instruments

## Repo layout

```
R/
  00_get_acs.R             Census API pull (needs CENSUS_API_KEY)
  01_build_data.R          clean, merge, geocode, build variables
  02_hedonic_models.R      regressions, implicit prices, house type predictions
  03_price_index.R         tract fixed effects price index
  04_race_and_location.R   race coefficients under different tract controls
  05_spatial.R             Moran's I, spatial lag model, maps
run_all.R                  runs 01 through 05 in order
data/acs2017.csv           tract race and income
output/                    tables (.csv, .html) and figures
paper/                     final paper (PDF)
```

## Running it

1. Download the raw files into `data/raw/` (see [`data/raw/README.md`](data/raw/README.md)).
2. Open `sw-hedonic.Rproj` in RStudio.
3. Install packages once: `install.packages(c("tidyverse", "sf", "fixest", "modelsummary", "jsonlite"))`
4. Run `source("run_all.R")`. It takes a couple of minutes, mostly the distance calculations.

Built with R 4.6.
