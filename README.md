# Impact of Protected Areas on Peru's Environment and Economy

Replication code for my master's thesis, *"Achieving Sustainable Development: The Impact of Protected Areas on Peru's Environment and Economy"* (Master's in Development Economics, Université Paris 1 Panthéon-Sorbonne, 2026).

The project estimates the causal effect of protected areas (PAs) on (1) deforestation and (2) local household economic outcomes in Peru, using staggered difference-in-differences methods.

## Research Questions

1. Do protected areas reduce deforestation?
2. What are their effects on local household income and expenditures?
3. Do the effects differ between Amazon and non-Amazon regions?

## Data

| Data | Source | Use |
|---|---|---|
| Forest cover (2000) and annual forest loss | Hansen et al., Global Forest Change v1.11 (2023), via Google Earth Engine | Deforestation outcome |
| Protected areas (with gazettement year, `STATUS_YR`) | World Database on Protected Areas (WDPA) | Treatment and timing |
| District boundaries (`ubigeo` codes) | Peruvian administrative shapefile | Spatial unit, matching pixels to districts |
| Household outcomes (income, expenditures, poverty) | ENAHO "Sumaria" household surveys, INEI, 2004-2024 | Economic outcomes |
| Elevation and slope | SRTM, via `elevatr` | Baseline balance tables |
| Roads (2004) and cities (>50k inhabitants) | Peru roads shapefile, `maps::world.cities` | Baseline balance tables |


## Empirical Strategy

- **Unit of analysis:**
  - *Deforestation:* 1 km x 1 km pixels (aggregated from Hansen's 30 m resolution), 2004-2023. Only pixels that were majority forested in 2000 are kept. The panel has roughly 677,000 pixels and 13.5 million pixel-year observations.
  - *Economic outcomes:* district x year panel built from ENAHO household surveys, aggregated with survey weights.
- **Treatment:** a pixel (or district) is treated from the year a PA is gazetted. PAs created before 2004 or after 2023 are excluded from the study sample.
- **Estimators:**
  - Two-way fixed effects (TWFE) with `fixest`, with and without region-by-year fixed effects, as a benchmark.
  - Callaway and Sant'Anna (2021) staggered difference-in-differences with `did` (never-treated control group), with simple, dynamic (event-study) and group aggregations.
- **Robustness and extensions:**
  - Placebo test with randomly assigned fake treatment years on never-treated pixels.
  - Heterogeneity analysis: Amazon vs non-Amazon regions.
  - Baseline balance tables (topography, distance to cities and roads, 2004 economic outcomes).

## Repository Structure

| Script | Description |
|---|---|
| `Peru.00.Master.R` | Loads packages and defines all file paths |
| `Peru.01.Data_construction.R` | Builds the PA share panel, the economic outcomes panel (ENAHO), the deforestation pixel panel and the district panel. Includes the Google Earth Engine (JavaScript) code used to extract Hansen data |
| `Peru.01.Regressions.R` | TWFE and Callaway-Sant'Anna estimations, event studies, placebo test, Amazon heterogeneity |
| `Peru.03.covariates_matching.R` | Baseline covariates and balance tables |
| `Peru.04.Descriptive_stats.R` | Descriptive statistics |

Some steps are computationally heavy and were run on [Onyxia](https://www.onyxia.sh/), a free cloud platform, for more memory. The Hansen extraction was done on Google Earth Engine. These parts are marked in the scripts.


## Author

Cyprien Godineau
Master's in Development Economics, Université Paris 1 Panthéon-Sorbonne


## References

- Callaway, B. and Sant'Anna, P. (2021). Difference-in-Differences with Multiple Time Periods. *Journal of Econometrics*.
- Hansen, M. et al. (2013). High-Resolution Global Maps of 21st-Century Forest Cover Change. *Science*.
