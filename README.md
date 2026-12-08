# IPC_stats

A statistical point of view of the Israeli-Palestinian conflict. Project work for the
Stochastic Processes course of the MSc in Statistics and Data Science, University of Palermo
(2024–2025).

## Question

Where and when do conflict events happen, and does their intensity depend on the places
and the calendar around them? The events are treated as a spatio-temporal point pattern.

## Data

- **Events:** UCDP Georeferenced Event Dataset (GED 24.1), conflict "Israel: Palestine",
  events located in Israel. Only events with clear identification, a date known at least to
  the week, and a location precise within 25 km are kept. Coordinates are projected to the
  Israeli grid (EPSG:2039) and expressed in km.
- **Covariates**, built in `analysis/2_*` to `analysis/6_*`:
  - distance to the nearest place of worship;
  - distance to the nearest government or political site;
  - distance to the nearest checkpoint;
  - days from the nearest Hebrew calendar holiday;
  - days from the nearest Islamic calendar holiday.
- **Boundaries:** GADM 4.1 for Israel and Palestine.

## Models

All fitted with [`stopp`](https://cran.r-project.org/package=stopp) and `spatstat`
(`analysis/10_models.R`):

- **Inhomogeneous spatio-temporal Poisson processes** (`stppm`), with a quadratic
  space-time trend, with and without the covariates above, and an additive version with
  smooth terms in x, y and t. Each is checked with global diagnostics (`globaldiag`).
- **Log-Gaussian Cox processes** (`stlgcppm`), to account for the clustering that a Poisson
  process leaves unexplained.

## Structure

`analysis/` contains the numbered scripts, from data cleaning (`1_`) to covariate
construction (`2_`–`6_`), aggregation and shapefiles (`7_`–`8_`), exploratory analysis
(`9_`) and models (`10_`).
