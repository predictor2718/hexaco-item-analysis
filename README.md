# HEXACO-PI-R: Item & Scale Analysis

Psychometric item analysis of the 240-item [HEXACO Personality Inventory – Revised](https://hexaco.org/) in R, including item statistics, factor analysis, and reliability estimation.

The central question is whether the HEXACO's **sixth factor — Honesty-Humility — is empirically justified**, or whether a 5-factor (Big Five) structure fits the data equally well.

<p align="center">
  <img src="figures/fa_network.png" width="48%" alt="Dimension Correlation Network"/>
  <img src="figures/fa_loadings.png" width="48%" alt="Factor Loadings (6-factor)"/>
</p>

<p align="center">
  <img src="figures/fa_heatmap_6f.png" width="22%" alt="Factor Loadings Heatmap"/>
  <img src="figures/scree.png" width="25%" alt="Scree Plot"/>
  <img src="figures/dimcorrelation.png" width="25%" alt="Scale Intercorrelations"/>
</p>

<p align="center">
  <img src="figures/totCorr-HSinc.png" width="40%" alt="Item Difficulty vs. Discrimination (Honesty-Sincerity)"/>
  <img src="figures/reliability.png" width="55%" alt="Reliability"/>
</p>

## Data

This project uses the [HEXACO dataset](http://openpsychometrics.org/_rawdata/HEXACO.zip) from [Open Psychometrics](https://openpsychometrics.org/) (~22,700 responses to the 240-item HEXACO-PI-R questionnaire, 7-point scale).

## Setup

1. **Install R** (>= 4.0) from [r-project.org](https://www.r-project.org/)
2. **Download the data** from [openpsychometrics.org](http://openpsychometrics.org/_rawdata/HEXACO.zip) and unzip into `src_data/` so that `src_data/HEXACO/data.csv` exists
3. **Install packages** by running `setup.R`:
   ```r
   source("setup.R")
   ```

## Scripts

Run the scripts in numbered order. Each script sources its dependencies automatically.

| Script | Content |
|--------|---------|
| `01_data_preparation.R` | Load data, build item metadata, empirically detect and apply reverse-scoring (item-total correlation per facet), compute facet and dimension sum scores |
| `02_item_analysis.R` | Item descriptives, example histograms per dimension, corrected item-total correlations, difficulty-discrimination plots per facet (24 plots) |
| `03_scale_analysis.R` | Dimension descriptives, scale intercorrelations, EFA (5 vs 6 factor fit comparison), parallel analysis, factor loadings heatmap & scatter, dimension correlation network, reliability |

## HEXACO Dimensions & Facets

| Code | Dimension | Facets |
|------|-----------|--------|
| H | Honesty-Humility | Sincerity, Fairness, Greed-Avoidance, Modesty |
| E | Emotionality | Fearfulness, Anxiety, Dependence, Sentimentality |
| X | Extraversion | Expressiveness, Social Boldness, Sociability, Liveliness |
| A | Agreeableness | Forgivingness, Gentleness, Flexibility, Patience |
| C | Conscientiousness | Organization, Diligence, Perfectionism, Prudence |
| O | Openness | Aesthetics, Inquisitiveness, Creativity, Unconventionality |

Reverse-scoring is applied empirically: items with a negative corrected item-total correlation within their facet are reversed (8 − value).

## EFA Results: 5 vs 6 Factors

| Factors | RMSEA | TLI | CFI | BIC |
|---------|-------|-----|-----|-----|
| 5 (Big Five) | .043 | .574 | .592 | 281,496 |
| 6 (HEXACO) | .040 | .630 | .649 | **212,378** |

The 6-factor solution fits substantially better across all indices, supporting Honesty-Humility as a distinct factor beyond the Big Five.

## Required R Packages

tidyr, dplyr, tibble, moments, ggplot2, ggrepel, scales, psych, nFactors, igraph

## Reference

Ashton, M. C., & Lee, K. (2009). The HEXACO–60: A short measure of the major dimensions of personality. *Journal of Personality Assessment, 91*(4), 340–345.
